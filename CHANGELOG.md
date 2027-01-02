# Changelog

## 0.1.0.1

- Fix README links to examples and guides when viewed on Hackage, and link
  the `StreamFrame` Haddock reference to its definition in `Finnhub.Stream`.
- Enforce Finnhub's one-year date limit for institutional ownership and
  institutional portfolio in both the typed and generic REST builders. The
  next calendar anniversary is inclusive. A February 29 start uses February
  28 of the following year as its maximum end date.

## 0.1.0.0

- Add pure request builders and response interpretation for the 117 REST
  operations in the Finnhub Swagger inventory. Typed views preserve the
  original validated JSON where applicable.
- Ship the public `finnhub-api:transport` library. Its default HTTP client
  supports 28 listed GET operations with per-key pacing, deadlines and
  bounded retries. The support matrix lists additional account-scoped and
  loopback dispatch. Provider access depends on the caller's account.
- Add WebSocket sessions for trades, news and press releases, with
  subscription routing, bounded receive queues and reconnect policies.
- Include synthetic offline examples, HTTP and WebSocket loopback examples,
  and an account verification dry run. Archive CI builds and tests both
  Stack and Cabal source distributions and builds Haddock.
