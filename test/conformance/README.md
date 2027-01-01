# Sync conformance cases

These test vectors define the expected behaviour of every `doc/account-sync.md`
implementation. We maintain the canonical cases in `test/conformance` inside
`hs-toxsync` and run them through `Tox.Sync.ConformanceSpec`. Other
repositories pull updates using `tools/update-sync-conformance`.

`hs-toxsync` serves as the reference implementation. To add a case, write its
inputs and run the bless command:

```
BLESS=1 bazel run //hs-toxsync:testsuite -- --match /Tox.Sync.Conformance/
```

Running this fills in the expected results in place, so we should review the
generated diff before committing.

## Values

We represent test values in JSON:

- Bytes, keys, and IDs use lowercase hex.
- Enums are encoded as `"tag"` when fieldless or `{"tag": fields}` otherwise,
  using `account-sync.md` names in `snake_case` (e.g. `{"notice": {"text": "hi"}}`,
  `"account"`, `{"friend": "<key>"}`). Tox enums use names such as `"udp"`, and
  message kinds are `"normal"` and `"action"`.
- Absent optional values are encoded as `null`.
- Unknown value kinds (or known kinds carrying an unknown Tox enum value or
  chat-invite kind) decode to `{"unknown": kind}` and have no UI effect. An
  unknown `PictureFormat` falls back to `"original"`, matching its runtime
  behaviour.
- Messages that a version ignores (including unknown call actions) become
  `null`, while undecodable bytes become `"error"`.

## Labels

Behavioural cases assign shorthand labels to values. We can substitute a label
anywhere that value is expected:

| Label    | Value            | From                                                                                                              |
| -------- | ---------------- | ----------------------------------------------------------------------------------------------------------------- |
| `%name`  | a key            | the file's `keys`                                                                                                 |
| `&name`  | a `ChatId`       | the file's `chats`                                                                                                |
| `$name`  | a graph's ID     | the file's `graphs`: `{"account": key}`, `{"friend": [account, friend]}`, `{"group": id}` or `{"conference": id}` |
| `@label` | an event's ID    | the case's `events`                                                                                               |
| `#label` | an event's bytes | the case's `events`                                                                                               |

List `events` in topological order with dependencies before dependents:

- Event fields override `defaults`. Unless specified, `parents` is empty and
  `rank` defaults to `0` (or `1` plus the highest preceding parent rank).
- `{"chain": "c", "count": n}` expands into `n` notices (`c0` through
  `c{n-1}`), each parenting the next, starting after `after` if given. Notice
  `i` has text `"i"` and timestamp `i`, and the chain name refers to all events
  in the chain. If the chain or `defaults` sets `content`, every event in the
  chain uses that content instead.
- `{"raw": hex}` supplies arbitrary raw bytes (which do not need to be a valid
  event).

## Results

We sort unordered protocol lists before comparison: replies, `Summary` entries
(including heads and `Want` IDs), `History.before`, and account state. Events
remain in send order.

Account state follows the specification merge rules over events (wanted friends
and friend requests, persisted facts, merges, relay bots, read markers,
settings with encoding, and invites). Folding the same events in any order must
produce the same state.

## Files

- `codec.json` tests graph, blob, and heads IDs, event and session message
  encoding and decoding (including older, newer, and malformed inputs), packet
  framing and reassembly, setting edits that preserve unknown trailing fields,
  and pairing links.
- `state.json` tests folded account states and live fact updates.
- `store.json` tests event validation, graph heads, history frontiers, and
  display order.
- `session.json` tests store replies and step-by-step replica runs (`receive` a
  message, go `offline`, `author` an event, `home_add` events on the home, and
  `converse` until quiet, starting from `"session"` or explicit messages). The
  home answers from local storage (including `History`), and only the home
  produces `"role": "home"` replies.
- `wake.json` tests push notification scheduling (see Pushes below).
- `preview.json` tests encrypted push previews (see Previews below).
- `view.json` tests client chat views (see Views below).
- `view_random.json` tests randomised client chat views (see Views below).
- `home.json` tests home validation and handling of device events (see Homes
  below).
- `device.json` tests device reactions to events from the home (see Devices
  below).

## Pushes

The library never reads the system clock when scheduling pushes. Instead, these
cases track simulated time in milliseconds and advance either to the next step
or to the next scheduled wake time. If several steps share the same timestamp,
we run them in order.

All `devices` have a push endpoint (`["%phone"]` by default), and those listed
in `in_session` start in an active session. Each step carries a timestamp `at`
and one action:

| Action            | What happens                                                                              |
| ----------------- | ----------------------------------------------------------------------------------------- |
| `recorded`        | The home stores an event. It can also be a chain with one event `every` few milliseconds. |
| `heads`           | A device sends `Heads`.                                                                   |
| `summary`         | A device sends the `Summary` of a store with these events.                                |
| `session_started` | A device starts a session.                                                                |
| `session_ended`   | The session of a device ends.                                                             |
| `used`            | The user does something on a device or in the home (`%me`).                               |
| `answered`        | The user answers or declines a call.                                                      |

We treat an event as a friend event if its graph is a `friend` graph, and as a
group event otherwise. Setting `muted` on a step marks the chat as muted by the
user.

`pushes` lists the pushes emitted by the home together with their timestamps
(sorted by device key when timestamps tie). Each push consumes the next entry
in `answers`; once `answers` is exhausted, the push service accepts remaining
pushes.

| Answer                                | What happens                                                                        |
| ------------------------------------- | ----------------------------------------------------------------------------------- |
| `"accepted"`                          | The push service accepts the push.                                                  |
| `"gone"`                              | The push service no longer knows the endpoint.                                      |
| `"failed"`                            | The push service returns an error.                                                  |
| `{"failed": n}`                       | The push service returns an error and wants us to wait for `n` milliseconds.        |
| `"none"`                              | The push service never answers.                                                     |
| `{"late": {"after": n, "answer": …}}` | The push service answers after `n` milliseconds. Steps at the same time come first. |

## Previews

In each preview case, a home builds a `preview` for a push notification. The
`bytes` field holds the plaintext record before zero-padding, and `shown` is
the decoded preview displayed on the device (truncated if the original preview
was too large).

## Views

Because `hs-toxsync` does not implement a UI chat view, each client runs the
view cases against its own view model. We author the expected `view` by hand,
and blessing fills in only the encoded event `bytes`.

A client decodes `bytes` and renders `chat` (`{"friend": key}` or `{"group": id}`)
for account `keys.me`. The view lists messages and files in display order
without notices, and refusal reasons count only when displayed in the chat.
Each entry contains:

- `kind` (`"text"` or `"file"`).
- `text` (message body or file name).
- `mine` (whether we authored the entry).
- `state` (for outgoing entries, `"pending"` until sent by the home, then
  `"sent"`, and `"delivered"` once the friend confirms receipt, or `"failed"`
  if refused or unable to send; for incoming entries, `"received"`).
- `reason` (refusal reason reported by the home on failed entries).

`view_random.json` holds randomised chats authored by a home and devices. For
an outgoing message the home may write nothing, `Refused`, `Sent`, or `Sent`
followed by `Delivered`; for an outgoing file it may write nothing, `Refused`,
or a single `FileEnded`. A seeded generator in `tests/conformance_test.rs`
builds the cases while `model_view` computes the expected views, and the
`story` field summarises each case in prose. Blessing regenerates the entire
file.

Blobs listed in `held` are already present locally on the device (for example,
files originally sent by that device). Test runners must store these blobs
before replaying events.

We run these cases in `apps/toxxi/tests/view_conformance_test.rs` (toxxi),
`Tox.Client.LinkedSpec` (hs-tox), `ViewConformanceTest` (kTox), and
`test/models/view_conformance_test.dart` (bTox).

## Homes

Each home implementation runs the home cases against its own model; as in the
view cases, blessing fills in only the encoded event `bytes`. The home runs
account `keys.me`, the linked device is `keys.device`, and Tox is currently
joined to the chats listed in `home`. When the home receives the case event
from the device in session, `outcome` must be one of:

- `"sends"` to deliver the message to the chat.
- `"fetches"` to fetch the file blob from the device before sending.
- `"refused"` to record a `Refused` event with a reason.
- `"dropped"` to ignore the event (e.g. from an unauthorised device).
- `"kept"` to persist the event in the account graph (every home must keep
  every device-writable account event).

Groups in `home.away` belong to the home Tox instance but are temporarily
disconnected (such as after a restart). Groups in `home.gone` were removed from
Tox (such as after a kick). In a case with `away`, the home receives the event
while out of that group, and `away` specifies the immediate outcome (`"waits"`
means deferred). The home then restarts, reconnects to away groups, and rejoins
gone groups, after which `outcome` specifies the final result. Any other `away`
value matches `outcome`.

If an outcome depends on optional home capabilities, we express it as a choice
object (in `away` as well), such as `{"with_group_files": …, "without": …}`
depending on whether the home supports group file sharing.

We run these cases in `apps/toxxi/tests/home_conformance_test.rs` (toxxi),
`Tox.Client.HomeSpec` (hs-tox), and `HomeConformanceTest` (kTox).

## Devices

Each device implementation with an auto-accept threshold runs the device cases
against its own model; as in the home cases, blessing fills in only the encoded
event `bytes`. The account is `keys.me`, the device is `keys.device`, and the
auto-accept limit is `auto_accept`. After receiving the case events from the
home in session, `accepts` must list the exact files auto-accepted with
`FileAnswered`.

We run these cases in `Tox.Client.LinkedSpec` (hs-tox), `LinkedConformanceTest`
(kTox), and `test/sync/device_conformance_test.dart` (bTox).
