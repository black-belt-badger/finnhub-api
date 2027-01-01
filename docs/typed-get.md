# Typed GET operations

Builders return the same pure `Operation` type as the generic REST API. Supply
a response status and bytes to `interpretResponse`, or pass the operation to
`Finnhub.Client.execute`. Both paths use the same request contract. For the new
typed views, `Finnhub.Typed.typedValue` returns the typed fields and
`Finnhub.Typed.typedJSON` retains the validated response, including unknown
fields and the distinction between absent and explicitly null values.

The package suite exercises each builder through its public export and
compares the 28 distinct operation IDs to the initial GET inventory. CI runs
that suite from both the Stack and Cabal source archives.

| Operation ID | Haskell builder |
| --- | --- |
| company-profile2 | `Finnhub.companyProfile` |
| quote | `Finnhub.stockQuote` |
| symbol-search | `Finnhub.Discovery.searchSymbols` |
| stock-symbols | `Finnhub.Discovery.stockSymbols` |
| market-status | `Finnhub.Discovery.marketStatus` |
| market-holiday | `Finnhub.Discovery.marketHolidays` |
| crypto-exchanges | `Finnhub.Discovery.cryptoExchanges` |
| crypto-symbols | `Finnhub.Discovery.cryptoSymbols` |
| forex-exchanges | `Finnhub.Discovery.forexExchanges` |
| forex-symbols | `Finnhub.Discovery.forexSymbols` |
| country | `Finnhub.Discovery.countries` |
| market-news | `Finnhub.Events.marketNews` |
| company-news | `Finnhub.Events.companyNews` |
| earnings-calendar | `Finnhub.Events.earningsCalendar` |
| company-earnings | `Finnhub.Events.companyEarnings` |
| recommendation-trends | `Finnhub.Events.recommendationTrends` |
| ipo-calendar | `Finnhub.Events.ipoCalendar` |
| company-peers | `Finnhub.Fundamentals.companyPeers` |
| company-basic-financials | `Finnhub.Fundamentals.companyBasicFinancials` |
| financials-reported | `Finnhub.Fundamentals.financialsReported` |
| filings | `Finnhub.Fundamentals.filings` |
| insider-sentiment | `Finnhub.Fundamentals.insiderSentiment` |
| insider-transactions | `Finnhub.Fundamentals.insiderTransactions` |
| fda-committee-meeting-calendar | `Finnhub.AlternativeData.fdaMeetings` |
| stock-lobbying | `Finnhub.AlternativeData.stockLobbying` |
| stock-usa-spending | `Finnhub.AlternativeData.stockUsaSpending` |
| stock-uspto-patent | `Finnhub.AlternativeData.stockPatents` |
| stock-visa-application | `Finnhub.AlternativeData.stockVisas` |

## Consumer details

- Join a calendar entry to earnings history using the symbol, fiscal year
  and quarter when all three are present. Actuals and estimates can be
  missing independently. The [synthetic test](../test/TypedSpec.hs) joins
  a scheduled event without an actual to a history row with an actual of zero.
- For latest SEC filings, use `AllFilers`. For latest insider transactions,
  use `LatestTransactions`, which sends `symbol=`. The provider documents up
  to 250 filings or 100 transactions per request. Use date bounds to narrow
  a query. [Filings](https://finnhub.io/docs/api/filings) ·
  [Insider transactions](https://finnhub.io/docs/api/insider-transactions)
- Article, filing, award, meeting and patent links are metadata. A caller
  chooses whether to retrieve a linked resource.

The [REST inventory](../derived/operations.md) records access and lifecycle
separately from local verification. These 28 builders cover 13 operations
with positive Free evidence and 15 listed candidates. Account access and
live responses remain unverified.
