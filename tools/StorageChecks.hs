module Main (main) where

import Control.Exception (bracket)
import Control.Monad (unless)
import qualified Data.ByteString.Char8 as Bytes
import Data.List (sort)
import System.Directory (doesDirectoryExist, listDirectory, removeDirectory, removeFile, renameDirectory)
import System.Environment (getArgs, getEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (ReadMode), hGetLine, withFile)
import System.IO.Error (isAlreadyExistsError, tryIOError)
import qualified System.Posix.Directory as Posix
import System.Posix.Files
  ( createSymbolicLink, deviceID, fileID, getFdStatus, getSymbolicLinkStatus, isDirectory )
import System.Posix.IO (OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Temp (mkdtemp)
import System.Posix.Types (DeviceID, Fd, FileID)
import System.Process (readProcessWithExitCode)
import Text.Read (readMaybe)

-- All values model small synthetic resource samples. The filesystem is used
-- only for fixture lifetime, held-state persistence and retained diagnostics.
newtype Grant = Grant Int deriving (Eq, Read, Show)

data Sample = Sample
  { mount :: Int
  , freeBytes :: Integer
  , freeInodes :: Int
  , pendingGrowth :: Integer
  , liveReaders :: Int
  , inputRevision :: Int
  , binding :: Int
  , grant :: Grant
  , acknowledgement :: Maybe Grant
  } deriving (Eq, Show)

data Failure
  = WrongMount | LowInodes | GrowthOverlap | ReaderActive | EvidenceConflict
  | AckMissing | CapacityReduced | ReleaseRequired | RootExists | RootChanged
  deriving (Eq, Show)

data Admission = Admitted Grant | Held Grant deriving (Eq, Read, Show)
data Release = Release Grant Grant Int deriving (Eq, Show)

valid :: Sample
valid = Sample 12 96 12 0 0 3 3 (Grant 3) (Just (Grant 3))

capacity :: Sample -> Either Failure ()
capacity sample
  | mount sample /= 12 = Left WrongMount
  | freeInodes sample <= 10 = Left LowInodes
  | pendingGrowth sample > 0 = Left GrowthOverlap
  | freeBytes sample - 32 <= 20 = Left CapacityReduced
  | otherwise = Right ()

reconcile :: Sample -> Either Failure ()
reconcile sample
  | binding sample /= inputRevision sample = Left EvidenceConflict
  | acknowledgement sample /= Just (grant sample) = Left AckMissing
  | otherwise = Right ()

resume :: Admission -> Maybe Release -> Sample -> (Admission, Either Failure ())
resume state release sample = case decision of
  Right () -> (Admitted (grant sample), Right ())
  Left CapacityReduced -> (Held (currentGrant state), Left CapacityReduced)
  Left problem -> (state, Left problem)
  where
    currentGrant (Held previous) = previous
    currentGrant (Admitted previous) = previous
    decision = do
      reconcile sample
      capacity sample
      case state of
        Admitted previous -> unless (previous == grant sample) (Left ReleaseRequired)
        Held previous -> unless
          ( previous /= grant sample
            && release == Just (Release previous (grant sample) (inputRevision sample)) )
          (Left ReleaseRequired)

data Owned = Owned FilePath Fd (DeviceID, FileID)

ownedPath :: Owned -> FilePath
ownedPath (Owned path _ _) = path

withAllocated :: FilePath -> (Owned -> IO a) -> IO (Either Failure a)
withAllocated path action = do
  allocated <- tryIOError (Posix.createDirectory path 0o700)
  case allocated of
    Left problem | isAlreadyExistsError problem -> pure (Left RootExists)
    Left problem -> ioError problem
    Right () -> Right <$> withIdentity path action

-- Keep the descriptor open so the allocated inode cannot be reused while a
-- stale root name is still being checked.
withIdentity :: FilePath -> (Owned -> IO a) -> IO a
withIdentity path action = bracket (openFd path ReadOnly defaultFileFlags) closeFd $ \fd -> do
  status <- getFdStatus fd
  action (Owned path fd (deviceID status, fileID status))

teardown :: Sample -> Owned -> [FilePath] -> IO (Either Failure ())
teardown sample (Owned path _ expected) files
  | liveReaders sample /= 0 = pure (Left ReaderActive)
  | otherwise = do
      current <- tryIOError (getSymbolicLinkStatus path)
      case current of
        Right status | isDirectory status && (deviceID status, fileID status) == expected -> do
          expect "only fixture-owned entries" (sort files) . sort =<< listDirectory path
          mapM_ (removeFile . (path </>)) files
          expect "fixture has no residual entries" [] =<< listDirectory path
          removeDirectory path
          pure (Right ())
        _ -> pure (Left RootChanged)

expect :: (Eq a, Show a) => String -> a -> a -> IO ()
expect label expected actual =
  unless (actual == expected) $
    fail (label ++ " expected " ++ show expected ++ ", got " ++ show actual)

checkPair :: String -> Failure -> (Sample -> Either Failure ()) -> Sample -> IO ()
checkPair label reason gate changed = do
  expect label (Left reason) (gate changed)
  expect (label ++ " unchanged neighbor") (Right ()) (gate valid)
  putStrLn (label ++ " refused: " ++ show reason ++ "; unchanged neighbor passed")

main :: IO ()
main = do
  expect "fixture takes no caller-supplied path" [] =<< getArgs
  scratch <- getEnv "TMPDIR"
  parent <- mkdtemp (scratch </> "finnhub-storage-XXXXXX")
  withIdentity parent $ \ownedParent -> do
    ownershipChecks parent
    result <- withAllocated (parent </> "sample") exercise
    expect "allocated fixture cleaned" (Right ()) result
    expect "private parent cleaned" (Right ()) =<< teardown valid ownedParent []
  expect "no fixture residue" False =<< doesDirectoryExist parent
  putStrLn "PASS owned fixture teardown"

ownershipChecks :: FilePath -> IO ()
ownershipChecks parent = do
  let preExisting = parent </> "pre-existing"
      owned = parent </> "owned"
      moved = parent </> "moved"
  Posix.createDirectory preExisting 0o700
  expect "pre-existing root refused" (Left RootExists) =<<
    withAllocated preExisting (\root -> teardown valid root [])
  expect "pre-existing empty directory survives" True =<< doesDirectoryExist preExisting
  expect "pre-existing directory remains empty" [] =<< listDirectory preExisting
  result <- withAllocated owned $ \root -> do
    renameDirectory owned moved
    Posix.createDirectory owned 0o700
    writeFile (owned </> "marker") "replacement survives"
    expect "directory substitution refused" (Left RootChanged) =<< teardown valid root []
    expect "replacement marker preserved" "replacement survives" =<< readFile (owned </> "marker")
    -- Clean the decoys created by this control in the same private parent.
    removeFile (owned </> "marker")
    removeDirectory owned
    createSymbolicLink preExisting owned
    expect "symbolic-link substitution refused" (Left RootChanged) =<< teardown valid root []
    expect "symlink target survives" True =<< doesDirectoryExist preExisting
    removeFile owned
    renameDirectory moved owned
    expect "restored owned root cleaned" (Right ()) =<< teardown valid root []
  expect "substitution control completed" (Right ()) result
  removeDirectory preExisting
  putStrLn "PASS pre-existing path and substitutions refused; owned neighbor passed"

exercise :: Owned -> IO ()
exercise owned = do
  let fixture = ownedPath owned
      stateFile = fixture </> "admission"
      processing = "bounded synthetic result\n"
      primary = "synthetic processing failure\n"
      secondary = "synthetic teardown held for reader\n"
      names = ["synthetic.partial", "first-diagnostic", "teardown-diagnostic", "admission"]
      source = fixture </> "synthetic.partial"
      first = fixture </> "first-diagnostic"
      second = fixture </> "teardown-diagnostic"
      initial = Admitted (Grant 3)
      restarted = valid { inputRevision = 4, binding = 4, grant = Grant 4, acknowledgement = Just (Grant 4) }
  checkPair "wrong mount" WrongMount capacity valid { mount = 13 }
  checkPair "inode floor" LowInodes capacity valid { freeInodes = 10 }
  checkPair "overlapping growth" GrowthOverlap capacity valid { pendingGrowth = 1 }
  checkPair "conflicting evidence" EvidenceConflict reconcile valid { binding = 2 }
  checkPair "lost acknowledgement" AckMissing (snd . resume initial Nothing) valid { acknowledgement = Nothing }
  let (held, low) = resume initial Nothing valid { freeBytes = 52 }
  expect "reduced capacity enters hold" (Left CapacityReduced) low
  writeFile stateFile (show held)
  persisted <- readMaybe <$> readFile stateFile >>= maybe (fail "invalid persisted admission") pure
  expect "improved capacity with old acknowledgement stays held" (held, Left ReleaseRequired)
    (resume persisted Nothing valid)
  expect "old grant cannot release itself" (held, Left ReleaseRequired)
    (resume persisted (Just (Release (Grant 3) (Grant 3) 3)) valid)
  expect "stale release revision stays held" (held, Left ReleaseRequired)
    (resume persisted (Just (Release (Grant 3) (Grant 4) 3)) restarted)
  expect "fresh grant without release stays held" (held, Left ReleaseRequired)
    (resume persisted Nothing restarted)
  expect "fresh grant and current release resume" (Admitted (Grant 4), Right ())
    (resume persisted (Just (Release (Grant 3) (Grant 4) 4)) restarted)
  expect "stale dependent binding held" (Left EvidenceConflict) (reconcile valid { inputRevision = 4 })
  expect "unrelated capacity decision retained" (Right ()) (capacity valid { inputRevision = 4 })
  putStrLn "PASS persisted capacity hold and fresh-grant release"

  Bytes.writeFile source (Bytes.pack processing)
  writeFile first primary
  withFile source ReadMode $ \reader -> do
    expect "active reader holds teardown" (Left ReaderActive) =<< teardown valid { liveReaders = 1 } owned names
    writeFile second secondary
    expect "reader can finish" "bounded synthetic result" =<< hGetLine reader
  (status, contents, errors) <- readProcessWithExitCode "/bin/cat" [source] ""
  expect "joined child status" ExitSuccess status
  expect "joined child result" processing contents
  expect "joined child diagnostics" "" errors
  expect "retained source bytes" (Bytes.pack processing) =<< Bytes.readFile source
  expect "primary failure preserved" primary =<< readFile first
  expect "teardown diagnostic preserved" secondary =<< readFile second
  putStrLn "PASS both diagnostics and joined child result verified before teardown"
  expect "closed reader permits teardown" (Right ()) =<< teardown valid owned names
