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
