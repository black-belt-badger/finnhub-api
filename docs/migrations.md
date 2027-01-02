# Consumer migrations

Both examples in [examples/Main.hs](../examples/Main.hs) use synthetic inputs
and the exposed `Finnhub` module. From the root of either unpacked source
distribution, run one of these commands with GHC 9.10.3 and the build tool's
local dependencies already available. Stack also needs the cached snapshot
pinned by `stack.yaml.lock`.

```sh
stack --system-ghc --no-install-ghc --jobs 1 --lock-file error-on-write run finnhub-offline-example
cabal run --offline -j1 finnhub-offline-example
```

The program builds requests and interprets local byte strings without a token,
transport, or provider call. It exits unsuccessfully if an assertion fails.
After the quote smoke example, it prints `PASS CompanyIdentifier migration`
and `PASS ProviderFailure migration`.

## Choose one identifier for a company profile

A caller that previously collected optional identifier strings or assembled
query keys by hand can select a lookup key when reading its own input. For
each lookup, validate the selected value with `symbol`, `isin`, or `cusip`,
then wrap it in `BySymbol`, `ByIsin`, or `ByCusip`, respectively. Handle the
`Left ValidationError` before building the operation. For example, the
synthetic ISIN lookup uses `ByIsin` after validation.

```haskell
identifier <- ByIsin <$> isin "XZORCHARD017"
let operation = companyProfile identifier
pure (requestQuery (describeRequest operation))
```

Here the result is `Right [("isin", "XZORCHARD017")]`. Each
`CompanyIdentifier` carries a single checked value, so a call to
`companyProfile` emits exactly one identifier pair. The example also checks
the entire query for `BySymbol` and `ByCusip`, and checks that a malformed
ISIN produces `InvalidInput "isin"`. The symbol's raw `+` remains in the
query value. Encode it once when constructing your URL. Identifier smart
constructors check wire input locally. A passing check establishes no
instrument existence, provider access, or successful lookup.

## Handle a structured provider failure

A caller that previously treated HTTP 200 as success or sent every JSON body
to its quote parser can call `interpretResponse operation status bytes` and
dispatch on the result. In the example, `stockQuote` supplies the operation
and the synthetic response includes an error code and a string in the price field.

```json
{"error":{"code":"SYNTH_CLOSED","message":"Synthetic feed closed"},"c":"withheld"}
```

With status 200, pattern match on `Left (ProviderFailure payload)` to route
the provider failure to your application's error handling. `payload` is the
whole decoded Aeson `Value`, including `error` and `c`. The string in `c`
would fail quote parsing on its own. The example asserts that the structured
failure wins and that the full value is retained. The same bytes supplied
with status 429 yield `Left RateLimited`, which the example also asserts.
Handle other `Left` cases as response errors and inspect the `Response`
constructor on `Right` before using a quote.

The [response requirements](requirements.md#offline-rest-requirements)
describe recognized JSON errors and the separate rules for opaque downloads.

## Search and download Global Filings offline

Build a search with `filingSearch`, run it with `searchFilings`, and inspect
the `Response SearchResults` before selecting a filing. Use the ordered
`filingSymbols` list for the associated symbols. The decoder also accepts a
single text `symbol`. Both fields can coexist when they agree.

The [Finnhub search reference](https://api.finnhub.io/docs/api#global-filings-search)
uses a page number starting at 1. After each response, give
`Finnhub.Filings.nextFilingPage` the requested page and the number of matches
accepted before it. It stops on an empty page or when the reported total has
been reached. A mismatched page or ambiguous progress leaves the next
request to the caller. Use an application-level page budget for changing
result sets. Each additional page is a new, explicit POST.

Pass a document ID to `documentId` and use `downloadFiling` to obtain
complete bytes. The local HTTP client enforces its response-byte cap and
execution deadline. HTTP 206 and redirects are rejected. A strict provider
error envelope inside HTTP 200 is classified separately from document data.

From an extracted Stack archive, run `stack test` followed by
`stack exec finnhub-offline-example`. From an extracted Cabal archive, run
`cabal test --offline --enable-tests` followed by
`cabal run --offline finnhub-offline-example` with the package dependencies
already available. The [example](../examples/Main.hs) uses only supplied
bytes, and the test suite uses synthetic loopback peers.

`withLocalClient` enables the four listed Global Filings Search endpoints
locally. The fifth route, international filings, has a separate
`withApprovedInternationalFilingsClient` fixture opt-in. The provider
access labels are Paid for the four Global Filings routes and
Approval Required for international filings. These examples demonstrate
local transport and make no live requests.
