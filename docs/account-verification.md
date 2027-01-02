# Finnhub account verification

## Rehearse on loopback

`cabal test --offline --enable-tests --test-options='--match Free'` runs the
synthetic peer cases. Run `finnhub-account-rehearsal` without arguments to
print usage without sending a request. Pass `--loopback PORT` to use a
synthetic HTTP peer bound to `127.0.0.1`. The executable fixes the dummy
credential and fixture symbol internally.

| Operation | Fixture market | Requested window |
| --- | --- | --- |
| `company-profile2` | US | One profile snapshot |
| `company-earnings` | US | Up to four recent quarters |
| `recommendation-trends` | US | Route default window |

The client attempts each route at most once in table order, with up to
three total requests, a one-second deadline per request, a 256 KiB
response cap, and zero retries. An empty result or insufficient evidence
has its own outcome and can advance the rehearsal. Identity or market
mismatch, authentication failure, access denial, rate limiting, timeout
or any other rejection ends the sequence. A successful response needs
enough data for its check. For example, a recommendation needs a matching
symbol, a valid period and a reported count, which can be zero.

Each line of JSON contains the verification mode, operation, route, UTC
request time, intended market, requested window and outcome. The
executable emits no credential, query parameters, provider error message
or response payload. Use synthetic data for this command and its CI tests.

## Approve the first live run separately

[Issue #22](https://github.com/black-belt-badger/finnhub-api/issues/22)
requires a separate decision about the account and its permitted use.
The current Free plan is listed for personal use. Finnhub's terms
require written approval for business use of a personal plan and for
sharing provider data or results derived from it. Establish the plan
or written approval covering the intended use before requesting an
account credential or issuing a call. Keep credentials and any private
account evidence out of repository files, CI, issues and PRs.
[Finnhub pricing](https://api.finnhub.io/pricing) · [Finnhub terms](https://finnhub.io/terms-of-service)

Record the approved account scope, intended use, publication permission,
one US symbol, the three permitted operation IDs and their request windows,
a cap of three total calls and an expiry or one-session limit. Use a
separate live entry point only once that scope is confirmed. Stop at
the first quota or account error, out-of-scope response, timeout or other
rejection. Observations apply to the approved account, market and window.
An insufficient 200 stays inconclusive. Use a private destination for
permitted evidence. Publish only the outcomes authorized for publication.

The provider's Free pricing lists US coverage for fundamentals and
estimates, four quarters of EPS surprises, one month for the US earnings
calendar and one year of company news alongside its updates. Treat those
as published limits and record narrower account limits separately.
[Finnhub pricing](https://api.finnhub.io/pricing)

When planning any follow-up, use the initial transport inventory below.
Every ID remains unverified on a live account for this milestone.

| Evidence in the catalog | Operation IDs |
| --- | --- |
| Positive Free evidence (13) | `company-profile2`, `stock-lobbying`, `stock-usa-spending`, `stock-uspto-patent`, `stock-visa-application`, `country`, `earnings-calendar`, `company-earnings`, `recommendation-trends`, `company-news`, `filings`, `financials-reported`, `company-basic-financials` |
| Access unconfirmed (15) | `quote`, `fda-committee-meeting-calendar`, `crypto-exchanges`, `crypto-symbols`, `forex-exchanges`, `forex-symbols`, `ipo-calendar`, `market-news`, `symbol-search`, `insider-sentiment`, `insider-transactions`, `market-holiday`, `market-status`, `company-peers`, `stock-symbols` |

See the [operation catalog](../derived/operations.md) for per-route
provider references. Expand only within newly confirmed scope. Capture
each route's permitted market, history window and outcome while preserving
the distinction between the two inventory groups.

## Evaluate a restricted dataset only after a grant

[Issue #23](https://github.com/black-belt-badger/finnhub-api/issues/23)
starts with a specific gap confirmed by #22. Describe the gap and
proposed use, name the exact routes, markets, fields and time periods,
and request a fixed call budget and expiry. Ask what may be retained and
published and request a trial with no automatic conversion or purchase.
Get explicit authorization to send the request and a separate decision
before making any provider calls. If the grant is denied, unresolved or
expired, record that outcome and keep using the pure contracts locally.
Each additional product, including international filings, needs its own
confirmed scope. [Finnhub enterprise pricing](https://finnhub.io/pricing-startups-and-enterprise)
