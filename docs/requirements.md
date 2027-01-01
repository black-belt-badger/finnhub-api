# Offline REST requirements

All promises below apply to the pure API. The package examines status and
bytes supplied by its caller. The caller owns transport and provider access.

| Requirement | Owner | EARS requirement | Export | Witness | Context | Limit |
| --- | --- | --- | --- | --- | --- | --- |
| FH-API-001.r1 | API | IF a quote symbol is all whitespace THEN the API SHALL reject it before constructing the operation. | `symbol`, `stockQuote` | `FH-API-001.r1` | `quote-input` | Raw values are encoded by the caller. |
| FH-API-002.r1 | API | WHEN a response has status 429 THE API SHALL report rate limiting independently of the body. | `interpretResponse` | `FH-API-002.r1` | `http-status` | No rate scheduling. |
| FH-API-003.r1 | API | WHEN a valid quote omits an optional change THE API SHALL retain its absence. | `quoteChange` | `FH-API-003.r1` | `quote-fields` | JSON null also represents absence. |
| FH-API-004.r1 | API | WHEN a JSON response has status 200 and a recognized provider error THE API SHALL report the error before parsing success data. | `interpretResponse` | `FH-API-004.r1` | `json-error` | Recognized error values are documented below. |
| FH-API-005.r1 | API | IF a quote lacks a current price THEN THE API SHALL report an inconclusive observation. | `stockQuote`, `interpretResponse` | `FH-API-005.r1` | `quote-observation` | Numeric zero is an observed price. |
| FH-API-006.r2 | API | WHEN a download supplies a complete document with HTTP 200 THE API SHALL preserve its bytes, except for a complete recognized error envelope. | `downloadFiling`, `interpretResponse` | `FH-API-006.r2` | `complete-download` | Other statuses, including 206, are classified before inspecting the body. |
| FH-API-007.r1 | API | WHEN a filing contains symbol members THE API SHALL produce one ordered text list or report a response shape mismatch. | `searchFilings`, `filingSymbols` | `FH-API-007.r1` | `filing-symbols` | The singular alias must agree with the entire plural list. |
| FH-API-008.r1 | API | WHEN a filing search supplies metadata with absent or null filings THE API SHALL retain that metadata as inconclusive. | `searchFilings`, `SearchResults`, `Response` | `FH-API-008.r1` | `filing-metadata` | An explicit empty list reports no data for that page. |
| FH-API-009.r1 | API | WHEN a caller constructs an additional REST operation THE API SHALL validate the endpoint's accepted parameters and preserve supplied query values. | `restOperation`, `restQueryParameters` | `FH-API-009.r1` | `rest-query` | Latest insider transactions require an explicit empty symbol. |
| FH-API-010.r1 | API | WHEN a REST collection carries only metadata or no collection items THE API SHALL distinguish an inconclusive observation from an explicitly empty collection. | `restOperation`, `restPayloadJSON` | `FH-API-010.r1` | `rest-result` | Typed fields are validated. Dynamic metric and report objects retain their keys, values and units. |
| FH-API-011.r1 | API | WHEN constructing an AI Chat or in-filing search operation THE API SHALL preserve the supplied JSON body fields and reject unsupported streaming. | `aiChat`, `searchInFiling` | `FH-API-011.r1` | `rest-body` | AI Chat preserves message order and distinguishes omission from explicit false. |
| FH-API-012.r1 | API | WHEN constructing an indicator GET with named options THE API SHALL place each option in the query and reject duplicate or reserved keys. | `technicalIndicatorWithOptions` | `FH-API-012.r1` | `indicator-query` | Options contain raw text and the operation has no body. |
| FH-API-013.r1 | API | WHEN a candle response reports no data THE API SHALL return explicit absence if the response carries no values and reject contradictory values. | `restOperation`, `interpretResponse` | `FH-API-013.r1` | `candle-status` | The result describes only the supplied payload. |
| FH-API-014.r1 | API | WHEN a tick or NBBO response supplies parallel arrays THE API SHALL reject inconsistent lengths and counts. | `restOperation`, `restPayloadJSON` | `FH-API-014.r1` | `aligned-page` | A reported zero count can describe an empty page with absent arrays. |

The witnesses run in the `contracts` test suite. Each requirement applies
to the installed library and is replayed offline. Quote timestamps are
integer seconds. Missing timestamps carry no freshness claim. Company
capitalization and shares outstanding are in millions. Filing search elapsed
time is in milliseconds.

The [traceability manifest](traceability.tsv) records requirement revisions,
execution contexts, package components and the public export surface.
The [Finnhub traceability tests](../test/Traceability.hs) run with
`stack test` and check these fields against the library and test suite.
The [operation renderer](../tools/RenderOperations.hs) uses the public
inventory and accepts `--check FILE` for a read-only comparison.

The [storage fixture](../tools/StorageChecks.hs) exercises synthetic
admission, restart and teardown. Compile it with GHC on Unix and run it
without arguments with `TMPDIR` set to a private scratch directory. The
fixture allocates its own directory and uses embedded synthetic inputs.

Filing search decodes `symbols` as a text array and `symbol` as a one-element
list. If both are present, the lists must agree exactly. Missing members
remain absent and an empty array remains present. Null, other invalid types,
conflicting aliases and duplicate symbol members are shape mismatches.

JSON contracts recognize a nonblank string in the top-level `error` field or
an object with a numeric or nonblank string `code` in that field. For a
download, the complete JSON object must consist of one `error` member.
A structured download error can include a nonblank string `message` along
with its `code`. The envelope must contain only these members, with unique
names after decoding JSON escapes. A document identical to a recognized
envelope is indistinguishable from an error. Every other HTTP 200 body is
returned byte for byte, including duplicate-key and malformed JSON documents,
byte order marks, NUL and non-UTF-8 data.

The global filing filters operation expects an array of filter records.
International filing results use a text symbol when present. The in-filing
search preserves the JSON value of `symbol`, whose type is unspecified, and
uses the `documents` array to establish results.

For stock, forex and crypto candles, each observed row needs a timestamp
(`t`) and at least one price (`o`, `h`, `l` or `c`). Volume (`v`) is
optional. Every supplied column must have the same length. A missing or
null column supplies no values. For example, `{"t":[0],"c":[0]}` is an
observation at price zero, while `{"t":[0]}` is retained as
`InconclusiveWith`. Empty columns or `s: "no_data"` report explicit
absence. Mixed lengths and nonempty columns with `no_data` are shape errors.

An indicator observation requires numeric values for the requested series.
The interpreter validates any supplied status and time arrays and retains
additional series as supplied.

Airline price index and COVID-19 are outside the provider menu. Historical
access markers are paid for airline price index and free for COVID-19.
Current availability is unconfirmed for both. International filings
requires individual approval.

## Bounded model checks

The recorded loopback-only run used TLC breadth-first search on the packaged
[request model](../models/request.qnt) and
[response model](../models/response.qnt). TLC reported no errors in either
model and completed both searches.

| Model | Search depth | Generated states | Distinct states | States left on queue |
| --- | ---: | ---: | ---: | ---: |
| Request | 2 | 26 | 5 | 0 |
| Response | 2 | 901 | 30 | 0 |

Depth 2 describes the observed state graph. The initial state is at depth 1,
and every modeled choice is reachable in one transition. The queue emptied
after TLC explored the finite abstraction. The request model has five
intents. The response model combines five HTTP statuses (200, 401, 403, 429,
503) with six body tags (malformed, recognized failure, wrong type, absent
price, zero and price).

| Model | Invariant | Checked property |
| --- | --- | --- |
| Request | `oneIdentifier` | Each symbol, ISIN or CUSIP intent produces one key/value pair whose key matches the intent. |
| Request | `omissionAndEmpty` | Omission projects to no pair, and explicit empty projects to `("symbol", "")`. |
| Response | `statusFirst` | A modeled non-200 status always produces the status classification, regardless of the body tag. |
| Response | `providerFirst` | A recognized failure tag at HTTP 200 produces the provider classification. |
| Response | `noFalsePrice` | An observed result requires a zero or price body tag. |
| Response | `zeroObserved` | A zero body tag at HTTP 200 produces an observed result. |

The [contracts suite](../test/Spec.hs) replays the model distinctions with
public operations and concrete inputs:

- The `company-profile2` singleton-query test maps the three identifier
  intents to `BySymbol`, `ByIsin` and `ByCusip`. The insider transactions
  witness `FH-API-009.r1` maps explicit empty to
  `restOperation InsiderTransactions [("symbol", QueryText "")]` and checks
  the resulting pair. It maps omission to an empty input list, which that
  endpoint rejects with `InvalidInput "symbol"`. The model's omission state
  represents the absence of a pair before endpoint-specific validation.
- For `stockQuote`, `FH-API-002.r1` and its `statusCases` helper map the four
  non-200 statuses to `AuthenticationFailed`, `AccessDenied`, `RateLimited`
  and `ServiceFailure 503` with malformed bytes. The same malformed bytes at
  HTTP 200 produce `MalformedJson`. `FH-API-004.r1` maps recognized failure to
  `ProviderFailure` even with an invalid price field.
- For HTTP 200 quotes, `FH-API-003.r1` verifies an observed numeric price and
  `FH-API-005.r1` covers the remaining price tags. A string price yields
  `ResponseShapeMismatch`, an absent or null price yields `Inconclusive`, and
  a numeric zero yields `Observed` with price zero.
- Two deliberate response model changes produced counterexamples. Decoding
  malformed bytes at HTTP 401 before checking status violated `statusFirst`.
  Treating a missing price at HTTP 200 as observed violated `noFalsePrice`.
  The Haskell witnesses `FH-API-002.r1` and `FH-API-005.r1` expect
  `Left AuthenticationFailed` and `Right Inconclusive` for those cases.

The coverage counts apply to the model's abstract states. Concrete identifier
validation, URL encoding, byte-level JSON recognition, opaque file decoding
and other endpoints' payload schemas are outside these models. The Haskell
witnesses check selected concrete cases. Transport, authentication, rate
scheduling, live provider behavior and data freshness are outside the
formal evidence.
