# A connection-fatal error reports where its diagnostic came from

**Status: accepted.**

`ConnectionUseError`'s payload changes from `Text` to a structured `ConnectionError`:

```haskell
data ConnectionError
  = LocalConnectionError Text
  | ServerConnectionError ServerError
```

The split records provenance - whether the server announced the failure with a genuine error
report before the connection died, or the driver observed the death locally with no server
diagnostic at all. It exists because flattening a genuine server `FATAL` into prose throws away
the one machine-readable fact the server sent (its SQLSTATE), and inventing a SQLSTATE when the
server sent none would be a lie. Neither constructor changes what the failure *means*: the
connection is gone, the handle is spent, pools discard it. This is issue
[#341](https://github.com/nikita-volkov/hasql/issues/341).

## Provenance is not retryability

[ADR 0003](0003-the-fatal-side-of-useerror-needs-no-subdivision.md) rejected subdividing the
fatal side of `UseError`, and this document does not reopen that. The axis ADR 0003 rejected was
a *verdict* - `DriverUseError` existed only to answer "should you retry?" differently from
`ConnectionUseError`, and the answer was one the driver was not positioned to give. The
provenance split answers no question at all: both constructors are equally fatal, equally
uncatchable inside a session, equally discard-worthy to a pool. What differs is only what the
caller can honestly be told. A caller building a retry policy from `toSqlState` now sees
`Just "57P01"` when the server said `57P01` and `Nothing` when nobody said anything - the same
honest-primitives position ADR 0003 ended on, extended to the constructor it could not
previously reach.

## Only a genuine diagnostic counts as the server's word

Both adapters manufacture fatal-looking results of their own when a connection dies: libpq
synthesizes an error result with an empty SQLSTATE and a message like "SSL SYSCALL error: EOF
detected", and pqi-native produces the same shape at its `getResult` boundary. A genuine server
`FATAL` - `57P01` from `pg_terminate_backend`, say - is indistinguishable from these by result
status alone. So `ServerConnectionError` is selected only from a result error carrying a
nonempty SQLSTATE, never from `FatalError` status or nonempty message text, and when several
results precede the loss the first genuine diagnostic in operation order wins. Everything else -
synthetic results, bare EOF, refused sends, driver bugs - lands in `LocalConnectionError` with
whatever local text is available. SQLSTATEs are never spliced into prose and never parsed back
out of it.

One consequence is worth stating plainly: a server announcement sent as a *notice* rather than
an error result - AWS Aurora's crash-shutdown warning with `57P02` is the reported case - is not
observed at all, because Hasql consumes no notices. That failure is connection-fatal with
`toSqlState = Nothing`, exactly like a silent close. Capturing notices is separate work with its
own design constraints; it is deliberately not smuggled in here.

## A spent handle does not replay its terminal diagnostic

`Hasql.Connection.use` finishes the connection before returning `ConnectionUseError`, and nothing
retains the diagnostic afterwards. A later `use` on the same handle reports
`LocalConnectionError "The connection is no longer available"` with `toSqlState = Nothing`,
however the handle became spent. Use after close is a local misuse condition, not a second
observation of the original failure; replaying the original SQLSTATE would conflate the two
events and would require a terminal-reason store whose only reader is a caller who was already
told.

## Consequences

This is a breaking change to a public constructor: pattern matches, constructions and
`Session.onLibpqConnection` callbacks that build the error themselves all move from `Text` to
`ConnectionError`, and hasql-pool's observation rendering follows. `ServerError` itself is
unchanged. The rendering contract is unchanged in shape: `toMessage`/`toDetails` present the
selected payload without duplicating its primary message, and `toSqlState` delegates for
`ServerConnectionError` and reports `Nothing` for `LocalConnectionError`.
