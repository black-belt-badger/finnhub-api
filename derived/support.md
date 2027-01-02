# Finnhub release support matrix

Generated from the public contract and transport lists. Account observations are unverified.

| Operation | Method and path | Published access | HTTP transport | Account evidence |
| --- | --- | --- | --- | --- |
| company-profile2 | `GET /api/v1/stock/profile2` | Free within limits | Default and account-scoped | Unverified |
| quote | `GET /api/v1/quote` | Unconfirmed | Default and account-scoped | Unverified |
| global-filings-search | `POST /api/v1/global-filings/search` | Paid | Account-scoped or loopback | Unverified |
| global-filings-download | `GET /api/v1/global-filings/download` | Paid | Account-scoped or loopback | Unverified |
| fda-committee-meeting-calendar | `GET /api/v1/fda-advisory-committee-calendar` | Unconfirmed | Default and account-scoped | Unverified |
| stock-lobbying | `GET /api/v1/stock/lobbying` | Free within limits | Default and account-scoped | Unverified |
| stock-usa-spending | `GET /api/v1/stock/usa-spending` | Free within limits | Default and account-scoped | Unverified |
| stock-uspto-patent | `GET /api/v1/stock/uspto-patent` | Free within limits | Default and account-scoped | Unverified |
| stock-visa-application | `GET /api/v1/stock/visa-application` | Free within limits | Default and account-scoped | Unverified |
| crypto-exchanges | `GET /api/v1/crypto/exchange` | Unconfirmed | Default and account-scoped | Unverified |
| crypto-symbols | `GET /api/v1/crypto/symbol` | Unconfirmed | Default and account-scoped | Unverified |
| country | `GET /api/v1/country` | Free within limits | Default and account-scoped | Unverified |
| forex-exchanges | `GET /api/v1/forex/exchange` | Unconfirmed | Default and account-scoped | Unverified |
| forex-symbols | `GET /api/v1/forex/symbol` | Unconfirmed | Default and account-scoped | Unverified |
| earnings-calendar | `GET /api/v1/calendar/earnings` | Free within limits | Default and account-scoped | Unverified |
| company-earnings | `GET /api/v1/stock/earnings` | Free within limits | Default and account-scoped | Unverified |
| recommendation-trends | `GET /api/v1/stock/recommendation` | Free within limits | Default and account-scoped | Unverified |
| ipo-calendar | `GET /api/v1/calendar/ipo` | Unconfirmed | Default and account-scoped | Unverified |
| company-news | `GET /api/v1/company-news` | Free within limits | Default and account-scoped | Unverified |
| market-news | `GET /api/v1/news` | Unconfirmed | Default and account-scoped | Unverified |
| symbol-search | `GET /api/v1/search` | Unconfirmed | Default and account-scoped | Unverified |
| filings | `GET /api/v1/stock/filings` | Free within limits | Default and account-scoped | Unverified |
| financials-reported | `GET /api/v1/stock/financials-reported` | Free within limits | Default and account-scoped | Unverified |
| insider-sentiment | `GET /api/v1/stock/insider-sentiment` | Unconfirmed | Default and account-scoped | Unverified |
| insider-transactions | `GET /api/v1/stock/insider-transactions` | Unconfirmed | Default and account-scoped | Unverified |
| market-holiday | `GET /api/v1/stock/market-holiday` | Unconfirmed | Default and account-scoped | Unverified |
| market-status | `GET /api/v1/stock/market-status` | Unconfirmed | Default and account-scoped | Unverified |
| company-basic-financials | `GET /api/v1/stock/metric` | Free within limits | Default and account-scoped | Unverified |
| company-peers | `GET /api/v1/stock/peers` | Unconfirmed | Default and account-scoped | Unverified |
| stock-symbols | `GET /api/v1/stock/symbol` | Unconfirmed | Default and account-scoped | Unverified |
| airline-price-index | `GET /api/v1/airline/price-index` | Unconfirmed | Pure only | Unverified |
| bank-branch | `GET /api/v1/bank-branch` | Paid | Account-scoped or loopback | Unverified |
| covid-19 | `GET /api/v1/covid19/us` | Unconfirmed | Pure only | Unverified |
| congressional-trading | `GET /api/v1/stock/congressional-trading` | Paid | Account-scoped or loopback | Unverified |
| earnings-call-live | `GET /api/v1/stock/earnings-call-live` | Paid | Account-scoped or loopback | Unverified |
| company-earnings-quality-score | `GET /api/v1/stock/earnings-quality-score` | Paid | Account-scoped or loopback | Unverified |
| company-esg-score | `GET /api/v1/stock/esg` | Paid | Account-scoped or loopback | Unverified |
| company-historical-esg-score | `GET /api/v1/stock/historical-esg` | Paid | Account-scoped or loopback | Unverified |
| investment-themes | `GET /api/v1/stock/investment-theme` | Paid | Account-scoped or loopback | Unverified |
| stock-presentation | `GET /api/v1/stock/presentation` | Paid | Account-scoped or loopback | Unverified |
| social-sentiment | `GET /api/v1/stock/social-sentiment` | Paid | Account-scoped or loopback | Unverified |
| supply-chain-relationships | `GET /api/v1/stock/supply-chain` | Paid | Account-scoped or loopback | Unverified |
| transcripts | `GET /api/v1/stock/transcripts` | Paid | Account-scoped or loopback | Unverified |
| transcripts-list | `GET /api/v1/stock/transcripts/list` | Paid | Account-scoped or loopback | Unverified |
| bond-price | `GET /api/v1/bond/price` | Paid | Account-scoped or loopback | Unverified |
| bond-profile | `GET /api/v1/bond/profile` | Paid | Account-scoped or loopback | Unverified |
| bond-tick | `GET /api/v1/bond/tick` | Paid | Account-scoped or loopback | Unverified |
| bond-yield-curve | `GET /api/v1/bond/yield-curve` | Paid | Account-scoped or loopback | Unverified |
| crypto-candles | `GET /api/v1/crypto/candle` | Paid | Account-scoped or loopback | Unverified |
| crypto-profile | `GET /api/v1/crypto/profile` | Paid | Account-scoped or loopback | Unverified |
| etfs-allocation | `GET /api/v1/etf/allocation` | Paid | Account-scoped or loopback | Unverified |
| etfs-country-exposure | `GET /api/v1/etf/country` | Paid | Account-scoped or loopback | Unverified |
| etfs-holdings | `GET /api/v1/etf/holdings` | Paid | Account-scoped or loopback | Unverified |
| etfs-profile | `GET /api/v1/etf/profile` | Paid | Account-scoped or loopback | Unverified |
| etfs-sector-exposure | `GET /api/v1/etf/sector` | Paid | Account-scoped or loopback | Unverified |
| indices-constituents | `GET /api/v1/index/constituents` | Paid | Account-scoped or loopback | Unverified |
| economic-calendar | `GET /api/v1/calendar/economic` | Paid | Account-scoped or loopback | Unverified |
| economic-data | `GET /api/v1/economic` | Paid | Account-scoped or loopback | Unverified |
| economic-code | `GET /api/v1/economic/code` | Paid | Account-scoped or loopback | Unverified |
| newsroom | `GET /api/v1/stock/newsroom` | Paid | Account-scoped or loopback | Unverified |
| revenue-breakdown2 | `GET /api/v1/stock/revenue-breakdown2` | Paid | Account-scoped or loopback | Unverified |
| forex-candles | `GET /api/v1/forex/candle` | Paid | Account-scoped or loopback | Unverified |
| forex-rates | `GET /api/v1/forex/rates` | Paid | Account-scoped or loopback | Unverified |
| global-filings-search-filter | `GET /api/v1/global-filings/filter` | Paid | Account-scoped or loopback | Unverified |
| international-filings | `GET /api/v1/stock/international-filings` | Individual approval | Explicit individual approval | Unverified |
| mutual-fund-country-exposure | `GET /api/v1/mutual-fund/country` | Paid | Account-scoped or loopback | Unverified |
| mutual-fund-eet | `GET /api/v1/mutual-fund/eet` | Paid | Account-scoped or loopback | Unverified |
| mutual-fund-eet-pai | `GET /api/v1/mutual-fund/eet-pai` | Paid | Account-scoped or loopback | Unverified |
| mutual-fund-holdings | `GET /api/v1/mutual-fund/holdings` | Paid | Account-scoped or loopback | Unverified |
| mutual-fund-profile | `GET /api/v1/mutual-fund/profile` | Paid | Account-scoped or loopback | Unverified |
| mutual-fund-sector-exposure | `GET /api/v1/mutual-fund/sector` | Paid | Account-scoped or loopback | Unverified |
| company-capex-estimates | `GET /api/v1/stock/capex-estimate` | Paid | Account-scoped or loopback | Unverified |
| company-dps-estimates | `GET /api/v1/stock/dps-estimate` | Paid | Account-scoped or loopback | Unverified |
| company-ebit-estimates | `GET /api/v1/stock/ebit-estimate` | Paid | Account-scoped or loopback | Unverified |
| company-ebitda-estimates | `GET /api/v1/stock/ebitda-estimate` | Paid | Account-scoped or loopback | Unverified |
| company-eps-estimates | `GET /api/v1/stock/eps-estimate` | Paid | Account-scoped or loopback | Unverified |
| company-fcf-estimates | `GET /api/v1/stock/fcf-estimate` | Paid | Account-scoped or loopback | Unverified |
| company-gross-income-estimates | `GET /api/v1/stock/gross-income-estimate` | Paid | Account-scoped or loopback | Unverified |
| historical-price-target | `GET /api/v1/stock/historical-price-target` | Paid | Account-scoped or loopback | Unverified |
| company-net-income-estimates | `GET /api/v1/stock/net-income-estimate` | Paid | Account-scoped or loopback | Unverified |
| company-ocf-estimates | `GET /api/v1/stock/ocf-estimate` | Paid | Account-scoped or loopback | Unverified |
| company-pretax-income-estimates | `GET /api/v1/stock/pretax-income-estimate` | Paid | Account-scoped or loopback | Unverified |
| price-target | `GET /api/v1/stock/price-target` | Paid | Account-scoped or loopback | Unverified |
| company-revenue-estimates | `GET /api/v1/stock/revenue-estimate` | Paid | Account-scoped or loopback | Unverified |
| upgrade-downgrade | `GET /api/v1/stock/upgrade-downgrade` | Paid | Account-scoped or loopback | Unverified |
| isin-change | `GET /api/v1/ca/isin-change` | Paid | Account-scoped or loopback | Unverified |
| symbol-change | `GET /api/v1/ca/symbol-change` | Paid | Account-scoped or loopback | Unverified |
| institutional-ownership | `GET /api/v1/institutional/ownership` | Paid | Account-scoped or loopback | Unverified |
| institutional-portfolio | `GET /api/v1/institutional/portfolio` | Paid | Account-scoped or loopback | Unverified |
| institutional-profile | `GET /api/v1/institutional/profile` | Paid | Account-scoped or loopback | Unverified |
| news-sentiment | `GET /api/v1/news-sentiment` | Paid | Account-scoped or loopback | Unverified |
| press-releases | `GET /api/v1/press-releases` | Paid | Account-scoped or loopback | Unverified |
| sector-metric | `GET /api/v1/sector/metrics` | Paid | Account-scoped or loopback | Unverified |
| stock-dividends | `GET /api/v1/stock/dividend` | Paid | Account-scoped or loopback | Unverified |
| company-executive | `GET /api/v1/stock/executive` | Paid | Account-scoped or loopback | Unverified |
| filings-sentiment | `GET /api/v1/stock/filings-sentiment` | Paid | Account-scoped or loopback | Unverified |
| financials | `GET /api/v1/stock/financials` | Paid | Account-scoped or loopback | Unverified |
| fund-ownership | `GET /api/v1/stock/fund-ownership` | Paid | Account-scoped or loopback | Unverified |
| historical-employee-count | `GET /api/v1/stock/historical-employee-count` | Paid | Account-scoped or loopback | Unverified |
| historical-market-cap | `GET /api/v1/stock/historical-market-cap` | Paid | Account-scoped or loopback | Unverified |
| ownership | `GET /api/v1/stock/ownership` | Paid | Account-scoped or loopback | Unverified |
| price-metrics | `GET /api/v1/stock/price-metric` | Paid | Account-scoped or loopback | Unverified |
| company-profile | `GET /api/v1/stock/profile` | Paid | Account-scoped or loopback | Unverified |
| revenue-breakdown | `GET /api/v1/stock/revenue-breakdown` | Paid | Account-scoped or loopback | Unverified |
| similarity-index | `GET /api/v1/stock/similarity-index` | Paid | Account-scoped or loopback | Unverified |
| stock-nbbo | `GET /api/v1/stock/bbo` | Paid | Account-scoped or loopback | Unverified |
| stock-bidask | `GET /api/v1/stock/bidask` | Paid | Account-scoped or loopback | Unverified |
| stock-candles | `GET /api/v1/stock/candle` | Paid | Account-scoped or loopback | Unverified |
| stock-basic-dividends | `GET /api/v1/stock/dividend2` | Paid | Account-scoped or loopback | Unverified |
| stock-splits | `GET /api/v1/stock/split` | Paid | Account-scoped or loopback | Unverified |
| stock-tick | `GET /api/v1/stock/tick` | Paid | Account-scoped or loopback | Unverified |
| technical-indicator | `GET /api/v1/indicator` | Paid | Account-scoped or loopback | Unverified |
| pattern-recognition | `GET /api/v1/scan/pattern` | Paid | Account-scoped or loopback | Unverified |
| support-resistance | `GET /api/v1/scan/support-resistance` | Paid | Account-scoped or loopback | Unverified |
| aggregate-indicator | `GET /api/v1/scan/technical-indicator` | Paid | Account-scoped or loopback | Unverified |
| ai-chat | `POST /api/v1/ai-chat` | Paid | Account-scoped or loopback | Unverified |
| search-in-filing | `POST /api/v1/global-filings/search-in-filing` | Paid | Account-scoped or loopback | Unverified |

## Streams and additional modes

- Trades use the default WebSocket session. News and press releases require explicit production scope.
- Guide-only reference lists and the spending archive remain loopback-only.
- International filings requires its own explicit approval.
- [Free verification #22](https://github.com/black-belt-badger/finnhub-api/issues/22) and [restricted evaluation #23](https://github.com/black-belt-badger/finnhub-api/issues/23) own live account evidence.
