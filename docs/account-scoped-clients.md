# Account-scoped clients

Use `grantRequest` with the exact operation, including its validated
query and JSON body, and the market label approved by the account owner.
Use `grantInternationalFilings` only for an individually approved
international-filings operation. Grant construction holds outside-menu
operations, guide-only lists and the spending archive. The caller supplies
the approved market and binds it to the request. The library cannot infer
entitlement or a market from ticker spelling. Provider replies can still
deny access.

Create an account scope with a destination, credential, policy, expiry and total
attempt cap. Pass it to `withAccountClient` with the named market. All
attempts share the same scope counter, including retries and reopened
clients. Check authorization before pacing and claim a permit immediately
before dispatch. Disable retries for one-shot checks. The usual HTTP
policy still controls the rolling request rate, deadlines and response
size. Expiry bounds a request including its pacing and retries. The
existing default HTTP allowlist is unchanged. For example, a synthetic
loopback fixture can grant the exact ISIN request for a bond profile and
a single ordinary JSON chat body, then use `execute` for both.

For streams, `grantSubscription` binds a market to the exact family and
wire symbol. A `StreamScope` binds a destination, credential, expiry and
connection-attempt cap to those grants. `withAccountSession` selects
one market. The initial dial and reconnects consume the shared cap.
The unscoped production WSS client accepts trades. Loopback can still
exercise all three wire families. A quiet timed read supplies no
entitlement or market-activity evidence.

A session owns a set of subscriptions and one delivery queue. Duplicate
`subscribe` calls are idempotent and do not register independent
consumers. A single `unsubscribe` removes that target. Applications
with independent subscriber ownership can manage references and fan-out
above the session. Buffered rows are filtered by subscription generation,
and a new connection starts with a clean delivery queue. The provider
sends no subscription acknowledgement or generation identifier. The
session cannot distinguish delayed provider data for the same symbol
that arrives after the new subscription has started. Cancel the session
callback to close the connection.

Loopback fixtures exercise the cap, market and request checks, family
filtering, generation changes, cancellation, and quiet reads with
invented credentials and payloads. Runtime errors omit raw credential
and handshake text. Links in responses remain inert.

See [account verification](account-verification.md) for the separately
authorized Free and restricted checks.
