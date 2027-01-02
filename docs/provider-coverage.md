# Provider coverage baseline

The [Finnhub Swagger 2.0 download](https://finnhub.io/static/swagger.json)
was retrieved on 2 January 2027. SHA-256:
`341adc6ad111fdb05e34f26703b1eedbe48405111d19f403fd0a6c69edfee07a`.
The [guide](https://finnhub.io/docs/api) embeds the same parsed document.
The [operation references](../derived/operations.md) give the public builders,
query rules and provider links. The [replay suite](../test/Replay.hs) exercises
each pure operation independently.

The packaged [TSV](../test/fixtures/finnhub-swagger-coverage.tsv) projects all
117 method/path/ID triples and the guide menu and premium flags, with
published query names and a marker for required fields. The column order
is ID, method, path, menu, premium flag, reviewed access, query names,
transport and result.
Dedicated results include typed Haskell projections and one byte result.
The remaining validated JSON cases retain their original fields.

Run `cabal test --offline --test-options='--match pinned'` against installed
dependencies. Both source archives package the same fixture. The test
compares the operation rows including reviewed tiers and scope, and checks
the documented actions for all three WebSocket families. Keep the snapshot
independent of the installed library when reviewing changes.

## Refreshing the source

1. Save the raw Swagger bytes and digest outside the package. Check for
   duplicate keys before ordinary JSON decoding. The known duplicate is
   `definitions.InstitutionalPortfolio`, whose two values are equal. A new
   or conflicting duplicate requires review.
2. Compare the normalized route, query names and requirements, menu and
   premium fields with the TSV. Review removals, additions and same-count
   scope changes individually. Check both WebSocket verbs against the
   provider samples for each family.
3. Reconcile pricing, the guide and the SDKs separately. Keep policy
   changes and retired rows in Git history. Check whether each existing
   exception still applies before refreshing the row.
4. Update library behavior and its independent witnesses where warranted.
   Keep the access evidence separate from customer entitlement and live
   verification.

For a machine-readable diff against a newly downloaded local document:

```sh
stack exec -- runghc -package=aeson -package=attoparsec tools/CheckProviderSnapshot.hs \
  /path/to/swagger.json test/fixtures/finnhub-swagger-coverage.tsv
```

Record the SHA-256 separately. The refresh check rejects conflicting
duplicates, checks the six actions in the guide's JavaScript examples and
flags the filing-download exception for review if Swagger gains a
response declaration. Review access evidence whenever the pricing page
changes, even when the Swagger premium flag stays the same.

## Known source differences

- Airline prices and US COVID data appear in Swagger outside the guide
  menu. Both remain pure pending lifecycle evidence.
- The filing download response is unspecified in Swagger; the public
  library interprets a successful response as bounded opaque bytes via
  the transport or bytes supplied by the pure caller.
- The indicator description models options as a GET body in Swagger.
  Provider examples send options such as timeperiod as query parameters.
- The guide supplies seven additional reference-list links, CSV modes and
  a spending archive selector. Alternate formats and SDK-only routes have
  their own evidence in [#24](https://github.com/black-belt-badger/finnhub-api/issues/24).
- Stream command evidence comes from the
  [trade](https://finnhub.io/docs/api/websocket-trades),
  [news](https://finnhub.io/docs/api/websocket-news) and
  [press release](https://finnhub.io/docs/api/websocket-press-releases)
  examples. Premium stream examples exercise the suffix on the action.

## Guide-linked reference lists

Import `Finnhub.ReferenceLists` for six default links and the explicit
ETF, mutual-fund and bond CSV links. These cover seven distinct paths.
The CSV view preserves all rows and columns as text, including any
header. The default links preserve bytes because their media and result
schemas are unspecified. Decode a default response according to the
contract established with the provider before selecting an identifier.

For example, the synthetic index list fixture returns the identifier
`SYN.ID`. Use that value with
`restOperation IndicesConstituents [("symbol", QueryText "SYN.ID")]`.
Use `withLocalClient` to exercise these through a loopback peer.
The standard HTTP client rejects all seven. Their tier, supported
representation and pagination remain unverified. These paths are tracked
outside the 117 Swagger operations.

## Archive and format modes

| Input | Evidence | Library behavior |
| --- | --- | --- |
| US spending with symbol and dates | Swagger JSON contract | Existing typed award lookup |
| US spending with `fileId` | [Guide archive links](https://finnhub.io/docs/api/stock-usa-spending) | `spendingArchive` supports the five linked selectors through a loopback client. The size cap, status handling and redirect refusal apply to the opaque body. |
| Stock ticks, NBBO and bond ticks with `format=json` | [Ticks](https://finnhub.io/docs/api/stock-tick), [NBBO](https://finnhub.io/docs/api/stock-nbbo) and [bond ticks](https://finnhub.io/docs/api/bond-tick) show this value in examples | Optional explicit JSON via the existing `restOperation` builders. The ordinary typed request can still omit it. |
| FX and crypto candles with a format selector, and other tick formats | [Python SDK](https://github.com/Finnhub-Stock-API/finnhub-python/blob/e1e7eb9cc43bf7364455b1208836c2786a525219/finnhub/client.py) exposes a format parameter | Current catalog keeps the declared candle inputs. Additional representations need provider contract evidence. |
| Price metrics with `date` | Python SDK sends a date omitted from Swagger | The symbol-only contract remains the supported mode. |

The archive is excluded from the standard HTTP scope. Provider media type,
retention and access evidence are pending. The archive selector is one mode
of an existing path and does not increase the Swagger route count.

## Additional typed REST results

Run `cabal run finnhub-typed-results-example` with preinstalled dependencies
for synthetic examples that also run from both source archives in CI.
The coverage fixture marks the operations with dedicated views.

`Finnhub.MarketData` covers the remaining price, technical and bond
responses. Stock bid/ask volumes remain separate from prices. Quote time
is Unix milliseconds and bond price and indicator series use Unix
seconds. Price and ratio fields use `Scientific`. Indicator options still
go through `technicalIndicatorWithOptions`; the view projects the column
named by the requested indicator. FX quote maps and pattern points
retain their dynamic keys and values. All views retain the original
validated response through `typedJSON`.

`Finnhub.Analyst` keeps each estimate metric explicit while projecting
the same period, year, quarter, bounds and analyst count. Monetary and
per-share estimates retain their provider units. The earlier EPS view
remains available in `Finnhub.Statements`. Price targets keep their
reported update date as text, while grade changes carry a Unix
timestamp in seconds.

`Finnhub.CompanyData` adds dated changes, reported ownership, company
history, press release metadata, and company and sector measures. The
SDK's additional price-metrics date parameter remains outside the
supported request. The response exposes the returned date and keeps its
dynamic metric keys as an object. Revenue line items and sector metric
definitions also remain dynamic. Filing and release URLs are inert text.

`Finnhub.FundData` adds fund profiles, allocations, geographic and
sector exposures, index constituents and economic releases. Weights and
release values preserve decimal precision. A reported zero remains
distinct from an absent value. Dates, release times and identifiers
remain provider text. EET and PAI expose the ISIN and disclosure object.
Their dynamic disclosure keys and null values remain intact.

`Finnhub.EnterpriseData` adds ordinary JSON chat, filing excerpts and
filter options, international filing metadata, and the alternative and
enterprise series. Chat widgets and related queries retain mixed text
and objects in order. The filing filter view follows the list shown in
the guide example. A standalone object like the Swagger schema describes
still produces a shape error. The filing-excerpt `symbol` field has no
declared representation and is retained as JSON. Dynamic ESG and KPI
keys and excerpt fields remain objects. Recording, transcript, filing,
presentation and article references never trigger a download. The
outside-menu airline and COVID contracts remain pure, and international
filings still requires the separate loopback opt-in.

The current Swagger baseline has a dedicated result for each of the
117 operations, including the opaque document download. A typed
projection can still expose an object for provider-defined keys. The
original JSON remains available through `typedJSON` for the views
introduced in this milestone.
