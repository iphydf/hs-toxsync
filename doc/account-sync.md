# Account sync

The `tox_sync` crate (`rs-toxcore-c/sync`) and `lib/sync` in bTox implement
this protocol.

An account can be used across multiple devices. Each device maintains a local
replica of the account state, and replicas converge by exchanging events over
Tox. Devices can record facts and intents even while offline, and the home
device applies them to the Tox network.

We do not currently support independent devices with separate Tox IDs syncing
friends and history, peer-to-peer sync without a home, friends seeing multiple
devices as a single identity, shared message IDs, edits, reactions, extra
encryption beyond Tox, mutually distrusting devices, or merging group histories
across multiple members (groups sync as observed by the home).

## Roles

-   **Home device**: the single device running the Tox identity for the account
    (two instances using the same key fight over the DHT), such as toxxi on a
    server or bTox for local profiles. The home turns Tox traffic into events
    and carries out intents recorded by other devices. It is also a replica.
-   **Replica**: any linked device other than the home. It uses a separate
    *device key* and has only the home as a friend. bTox represents the account
    as a separate profile backed by that key, while toxxi links with `/link`.
-   **Devices**: the device keys allowed to sync, managed on the home (in
    toxxi, `/device allow <friend>`, `/device remove <device>`) or from any
    device, and recorded in the account graph as `Device` and `DeviceGone` so
    every device knows which home friends are linked devices. The home is
    always included. Every friend receives `Hello`, but we only offer sync to
    linked devices; sync messages from other keys are ignored and create no
    state. The home records each device's Tox name with `Device` (and updates
    it on rename). The name should identify both device and client, like
    `Pixel 7 (toxxi)`, because a user may link several.
-   **Device info**: every device (including the home) publishes a `DeviceInfo`
    event listing its client, host, operating system, and held accounts. We
    write an initial `DeviceInfo` after catching up with the home and write a
    new one whenever any field changes. Because devices are Tox friends of the
    home, their `Connection` and `LastOnline` facts show when each device was
    online, allowing clients to show where every copy of the account runs and
    where other accounts live.

### Pairing

1.  The home displays `tox:<home address>?pair=<code>` as text and QR code. The
    code is 16 random hex-encoded bytes, single-use, and valid for 10 minutes.
2.  The new device generates a fresh device key and sends the home a friend
    request containing `pair:<code>`.
3.  If the code is valid, the home accepts the friend request, authorises the
    key as a linked device, and records a `Device` event. All other requests
    remain ordinary friend requests.

A replica starts with no events. Because a group or conference graph is shared
by all members, old events written by a device as an independent account in a
shared chat would become parents of new events, so the home drops those events
and all descendants. Any key previously used as a standalone account (like a
toxxi linked with `/link`) must leave prior chats and archive old events.

## Data model

### Events

We derive all state from immutable events encoded as msgpack arrays:

```
Event = [
  version: uint,          -- 3
  graph:   bin(32),       -- which graph it belongs to
  author:  bin(32),       -- device key of the device that wrote it
  parents: [bin(32)],     -- every head of the graph when it was written
  rank:    uint,          -- 1 + max(rank of parents), 0 for no parents
  time:    int,           -- author's clock, ms since the Unix epoch
  content: Content,
]
```

-   We compute the event ID as the SHA-256 hash of the exact encoded bytes.
    Devices store and forward those bytes unchanged so every device derives the
    same ID.
-   Listing all heads as parents merges concurrent branches on the next write.
-   `time` is for display only. It must be within 8.64 × 10¹⁵ ms of the epoch
    (the ECMAScript/Dart date range), or the event doesn't decode.

### Graphs

Graph IDs are deterministic. Any device can write the first event of a graph:

| Graph | ID | Holds |
|---|---|---|
| Account | `SHA-256("account" ‖ account_pk)` | Desired state and friend details |
| Friend chat | `SHA-256("friend" ‖ account_pk ‖ friend_pk)` | Messages and receipts |
| Group | `SHA-256("group" ‖ chat_id)` | Messages |
| Conference | `SHA-256("conference" ‖ conference_id)` | Messages |

The account graph is always synced in full. Conversation graphs can be synced
partially, with older history paged on demand.

### Content

`Content` is `[tag: uint, ...fields]`. Unknown tags are stored and forwarded
untouched and contribute nothing to state.

Within each msgpack integer width, we reserve the lower half for conversation
kinds and the upper half for account kinds, numbered sequentially without gaps.
In one byte, conversation tags start at 0 and account tags start at 64; once a
half fills up, numbering continues in two bytes (conversation from 128, account
from 192). Because `tox-proto` currently decodes only one-byte tags, adding
tags past 255 will require widening it first.

Account graph:

| Tag | Content | Merge rule |
|---|---|---|
| 64 | `WantFriend[pk: bin, request_message: str?, nospam: uint?]` | Per friend, last writer wins against `UnwantFriend`; any device, but never for the account's devices |
| 65 | `UnwantFriend[pk: bin]` | " |
| 66 | `ReadUpTo[graph: bin, event: bin, rank: uint]` | Per graph, highest rank wins; reads every event of that rank or lower |
| 67 | `FriendRequest[pk: bin, message: str]` | Pending until a later `WantFriend` or `UnwantFriend` for `pk`; home |
| 68 | `MergeChat[chat: ChatId, bot: bin, into: ChatId, into_bot: bin, merged: bool]` | Per `chat`, last writer wins; `chat` shows with `into`, whose bot `into_bot` relays its messages as `bot` does in `chat`; `merged: false` shows them apart; any device |
| 69 | `RelayBot[chat: ChatId, bot: bin, relays: bool]` | Per `chat`, last writer wins; `bot` relays another chat's messages in `chat`; `relays: false` stops; any device |
| 70 | `Fact[subject: Subject, value: Value]` | Per subject and value kind, last writer wins; home (see Facts and wishes) |
| 71 | `Want[subject: Subject, value: Value]` | What a device asks Tox to say; per subject and value kind, the last `Fact` or `Want` wins; any device |
| 72 | `ChatInvite[from: bin, kind: uint, name: str, invite: bin]` | Pending until answered; friend `from` invites the account to a chat of `kind` (as in `ChatId`) named `name` (empty for a conference); `invite` is what Tox joins with; home |
| 73 | `AnswerInvite[invite: bin, join: bool, password: str?]` | Per invite, last writer wins; `invite` is the `ChatInvite` event; `join` asks the home to join, with `password` for a group that has one; `false` declines; any device |
| 74 | `InviteJoined[invite: bin, chat: ChatId?, needs_password: bool]` | Per invite, last writer wins; the chat the home joined, or none where Tox refused; `needs_password` for a missing or wrong password; home |
| 75 | `Setting[scope: Scope, setting: Setting]` | Per scope and setting kind, last writer wins; any device (see Settings) |
| 76 | `ClearSetting[scope: Scope, kind: uint]` | Removes the setting of `kind` for `scope`, same rule; any device |
| 77 | `Device[pk: bin, name: str]` | Per `pk`, last writer wins against `DeviceGone`; `pk` is one of the account's devices, named `name`; any device |
| 78 | `DeviceGone[pk: bin]` | Same rule; `pk` is no longer one of the account's devices; any device, but never for the home |
| 79 | `NewChat[kind: uint, name: str, privacy: uint]` | The home founds a group (`kind` 0, `privacy` as in `Privacy`) or a conference (`kind` 1) named `name`; any device |
| 80 | `JoinChat[chat_id: bin, password: str?]` | The home joins a public group by its chat ID; any device |
| 81 | `InviteToChat[chat: ChatId, friend: bin]` | The home invites a friend to a chat; any device |
| 82 | `ChatJoined[intent: bin, chat: ChatId?]` | Per intent, last writer wins; what the home made of `NewChat` or `JoinChat` event `intent`: the chat, or none where Tox refused; home |
| 83 | `PushEndpoint[device: bin, url: str, key: bin, auth: bin, preview: bool]` | Per `device`, last writer wins, until a `DeviceGone` for it; where the home wakes `device` (see Waking devices), nowhere if `url` is empty; `preview` asks for a `Preview` in each push; only `device` itself |
| 84 | `DeviceInfo[device: bin, app: str, host: str, os: str, accounts: [HeldAccount]]` | Per `device`, last writer wins, until a `DeviceGone` for it; `device` runs the client `app` on `host` (a phone's device name or a computer's host name) with `os`, and the client holds `accounts`, this one too; only `device` itself |

`ChatId` is `[kind: uint, id: bin]`: 0 group, 1 conference.

`HeldAccount` is `[account: bin, name: str, home: bool]`, carrying the home
public key, account name, and whether this client is the home.

-   The home writes `WantFriend` and `UnwantFriend` to record the current friend
    list. Devices write these events to add, accept, or remove friends.
-   Both sides send `Read` after displaying a conversation to the end (see the
    session below). Older versions wrote `ReadUpTo` events instead, and we
    still accept those.
-   **Merged chats** (`MergeChat`): two chats bridged by a bot that relays each
    message as `<name> message`. A client merging them displays a single chat.
    Relayed messages appear under `name`. When both a message and the relayed
    copy arrive, only the first one is shown, counted as unread, and triggers a
    notification. Outgoing messages go to `into`. Clients that do not merge
    show both chats.
-   **Relay bots** (`RelayBot`) apply the same display formatting to a single
    unmerged chat. Merged chats use `MergeChat` instead.

#### Settings

Settings belong to the account and stay the same across all devices. They are
defined here so every client can understand them. Client-local settings stay
on the client.

```
Scope = Account                  -- tag 0
      | Conversation(graph: bin) -- tag 1
```

`Setting` is `[kind, [fields]]`, fields always in an array:

| Kind | Setting | Scope | Fields |
|---|---|---|---|
| 0 | `Mute` | Conversation | `until: uint?, mentions: bool`; no notifications until `until` (ms since the epoch; none = forever), except for messages naming the account where `mentions`; unread still counts |
| 1 | `PictureFormat` | Conversation | `format: uint`; camera/gallery pictures sent as they are (0) or as lossless QOI (1); unknown formats send as they are |

-   Per kind and scope, higher rank wins (breaking ties by higher event ID; we
    do not use timestamps). `ClearSetting` participates in the same ordering
    and restores the default.
-   A kind is one decision written whole, never merged with another of its
    kind. Independently changed things are separate kinds.
-   When updating a setting, preserve any trailing unknown fields unchanged.
    When writing a new setting from scratch, include no unknown fields.
-   Fields are only appended, each with a default meaning the old behaviour.
    Readers skip unknown fields. A change older readers would misread needs a
    new kind; readers knowing both act on the newer.
-   We store and forward unknown or undecodable settings unchanged without
    acting on them.
-   Encoded settings may be at most 1024 bytes; the home rejects anything
    larger.
-   We leave mention detection for `Mute` up to each client.

#### Invites

-   Invites remain visible on all devices until declined or joined.
-   A join is in progress while the latest answer is `join` with no subsequent
    `InviteJoined`. If `InviteJoined` carries no chat ID, the join failed and
    sending `join` again retries it.
-   Tox consumes an invite on first use and checks the group password
    afterward. A device answering `join` should prompt for a password if the
    group requires one.
-   If `InviteJoined` arrives without a chat ID after an earlier `InviteJoined`
    succeeded with a chat ID, the group rejected the home (e.g. wrong password)
    and the invite is spent.
-   After joining, clients display the chat from facts.

Conversation graphs:

| Tag | Content | Written by |
|---|---|---|
| 0 | `Received[from: bin?, sender: str, message: bin, kind: uint]` | Home, for incoming messages |
| 1 | `Send[sender: str, message: bin, kind: uint]` | Any device: "please send this" |
| 2 | `Sent[intent: bin]` | Home, once toxcore accepted the message |
| 3 | `Delivered[intent: bin]` | Home, on the friend's read receipt |
| 4 | `Notice[text: str]` | Home: anything else worth a line, in the home's words |
| 5 | `File[sender: str, file_id: bin?, name: str, size: uint, incoming: bool, blob: bin?]` | Home, when a transfer starts; any device, as "please send blob `blob`" |
| 6 | `FileEnded[file: bin, ok: bool, blob: bin?]` | Home, when it finishes or fails; `blob` is set, and held by the home, when it ended well |
| 7 | `FileAnswered[file: bin, accepted: bool]` | Any device: accept or decline an incoming `file`, or cancel an outgoing one; the home ends a file it no longer has as failed |
| 8 | `Call[sender: str, incoming: bool, video: bool]` | Home, when a call with the friend starts ringing |
| 9 | `CallEnded[call: bin, duration: uint?, declined: bool]` | Home, when `call` ends; `duration` connected time in ms, if any; `declined` if it rang here and was declined |
| 10 | `ReceivedPrivately[from: bin, sender: str, message: bin, kind: uint]` | Home, for a message to the account alone in a group |
| 11 | `SendPrivately[to: bin, sender: str, message: bin, kind: uint]` | Any device: "please send this to `to` alone"; `Sent` and `Delivered` answer it as they answer `Send` |
| 12 | `PeerJoined[peer: bin, name: str]` | Home, when `peer` joins the chat as `name` |
| 13 | `PeerLeft[peer: bin, name: str]` | Home, when `peer`, last named `name`, leaves the chat |
| 14 | `PeerRenamed[peer: bin, old: str, name: str]` | Home, when `peer` changes their name from `old` to `name` |
| 15 | `TopicSet[by: bin?, name: str, topic: str]` | Home, when `by`, named `name`, sets a group's topic |
| 16 | `TitleSet[by: bin?, name: str, title: str]` | Home, when `by`, named `name`, changes the chat's name: a conference's title or a group's name |
| 17 | `Moderated[by: bin?, name: str, peer: bin?, peer_name: str, role: Role?]` | Home, when `by`, named `name`, gives `peer` (`peer_name`) `role` in a group, or kicks them where `role` is absent |
| 18 | `Refused[event: bin, reason: str]` | Home: the home took the event from a device but can never carry it out. The reason is in the home's words |

-   `message` contains the exact raw bytes from Tox. Only clients displaying
    the message decode them, which preserves in-message formats such as the
    TRIfA V3 trailer.
-   `kind` is the Tox message type (normal or action).
-   `from` is the sender's key in groups and conferences, absent in friend
    chats. `sender` is the name at the time of writing.
-   Clients format tags 12 to 17 locally in the user's language. We omit a key
    when it is unknown to the home (in groups, our own key is the group self
    key) and leave `name` empty when Tox does not provide one. Names capture
    the display name at the time of the event.

**Last writer wins** compares `(rank, id)`: higher rank wins (a causally later
write always has a higher rank), then higher event ID. No clocks.

### Display order

We sort events by rank, effective time (`max(time, effective time of parents)`),
and event ID.

### Facts and wishes

Information from Tox about the account, friends, chats, and chat members is
stored as *facts*. Each fact is a typed value attached to a subject.

```
Subject = Account                 -- tag 0
        | Friend(pk: bin)         -- tag 1
        | Chat(chat: ChatId)      -- tag 2
        | Peer[chat: ChatId, pk: bin]  -- tag 3, someone else in a chat; our key in it is the chat's SelfKey
```

`Value` is `[kind, value]`; at most one value per kind per subject:

| Kind | Value | Subjects | Kept | Wish |
|---|---|---|---|---|
| 0 | `Name(str)` | Account, Friend, Chat, Peer | Account, Friend, Chat; Peer live | Account; Chat for conferences, whose name is their title |
| 1 | `StatusMessage(str)` | Account, Friend | yes | Account |
| 2 | `Status(UserStatus)` | Account, Friend, Peer | Account; Friend and Peer live | Account |
| 3 | `Connection(Connection)` | Account, Friend | live | |
| 4 | `Typing(bool)` | Friend | live | |
| 5 | `Topic(str)` | Chat, groups only: a conference's title is its name | yes | Chat |
| 6 | `Role(Role)` | Chat (ours), Peer | Chat; Peer live | Peer |
| 7 | `Privacy(Privacy)` | Chat | yes | Chat |
| 8 | `PeerLimit(uint)` | Chat | yes | Chat |
| 9 | `Password(str)` | Chat; empty for none | yes | Chat |
| 10 | `TopicLock(bool)` | Chat | yes | Chat |
| 11 | `VoiceState(VoiceState)` | Chat | yes | Chat |
| 12 | `Joined(bool)` | Chat | yes | Chat, `false` only: leave it |
| 13 | `SelfName(str)` | Chat, where our name in it is its own | yes | Chat |
| 14 | `Present(bool)` | Peer | live | Peer, `false` only: kick them |
| 15 | `Address(bin)` | Account, its Tox address | yes | |
| 16 | `Call(CallState)` | Friend, their call with the account | live | |
| 17 | `CallRelay(bool)` | Account: the home connects devices to its calls | live | |
| 18 | `SelfKey(bin)` | Chat, groups only: our key in it, which is its own | yes | |
| 19 | `Avatar(bin?)` | Account, Friend: the blob of their avatar image, none when they have none | yes | Account |
| 20 | `LastOnline(uint)` | Friend, while not online: when they were last online, in ms since the epoch | live | |

We reuse Tox's numeric enum values: `UserStatus` (0 online, 1 away, 2 busy),
`Connection` (0 none, 1 TCP, 2 UDP), `Role` (0 founder, 1 moderator, 2 user, 3
observer), `Privacy` (0 public, 1 private), and `VoiceState` (0 everyone, 1
moderators, 2 founder). `CallState` is 0 for none, `[1, video: bool]` while
ringing at the home, and 2 once answered by a device. Unknown kinds and values
are preserved and forwarded without UI effect.

-   *Kept* facts are `Fact` events in the account graph. The home writes them
    whenever Tox state changes so devices can read them offline.
-   *Live* facts change too often and are only true while the home is online.
    They're sent in-session (`Facts`) and never stored. Chat membership is
    live.
-   If a friend goes offline, or if a session starts while that friend is
    offline, the home sends `LastOnline`. We show it only while `Connection` is
    none.
-   A *wish* (`Want[subject, value]`) requests a fact value. For the kinds
    marked in the table, the home updates Tox to match and records the
    resulting fact. A refused wish leaves the fact unchanged. Wishes are
    declarative: repeating a wish is a no-op. Offline wishes apply upon reaching
    the home unless superseded by a higher-ranked `Fact` or `Want` for the same
    subject and kind.
-   Clients derive all displayed Tox state from facts.

## Bridging to Tox

The home makes toxcore match the account state:

-   **Incoming** messages become `Received` events in the conversation graph.
-   **Outgoing** messages start as `Send` events without a matching `Sent`.
    Once the friend is online, the home splits the message if needed, sends it
    via toxcore, and writes `Sent`. If the home crashes between toxcore
    accepting the message and `Sent` reaching disk, we resend it on restart (a
    rare duplicate is acceptable).
-   **Receipts** from friends produce `Delivered` events. For split messages,
    the receipt for the final chunk emits `Delivered`.
-   **Friends**: writing `WantFriend` for an unknown key sends a friend request
    or accepts a pending one, while `UnwantFriend` deletes the friend. If a
    newer event for the same friend already outranks a device event, we ignore
    the stale change. Incoming requests become `FriendRequest` events.
-   **Invites**: incoming invites produce `ChatInvite` events. When a device
    writes a `join` answer, the home calls `tox_group_invite_accept` (passing
    any password) or `tox_conference_join` once the inviting friend is online
    and records `InviteJoined`. If a group later rejects the home, we leave it
    and record a new `InviteJoined` with no chat ID. A later `join` on a spent
    invite resolves immediately (joined if the home is already in the chat,
    failed otherwise). Answers given directly on the home are recorded the same
    way.
-   **Facts**: Tox reports become `Fact` events (kept kinds, on change) or
    `Facts` messages to devices in session (live kinds). A session starts with
    all live facts. The devices are Tox friends of the home, and the home sends
    their `Connection` as for any friend, so each device sees which of the
    others are online.
-   **Wishes**: carried out with the matching Tox call (`tox_self_set_name`,
    `tox_group_set_topic`, `tox_group_set_role`, `tox_group_kick_peer`, ...).
-   **Avatars**: Tox sends avatars as file transfers of kind 1
    (`TOX_FILE_KIND_AVATAR`) using the image SHA-256 (the blob ID) as the file
    ID. The home accepts an avatar transfer from a friend unless the blob is
    already stored, verifies the SHA-256 hash, and records `Avatar` for that
    friend (size 0 clears the avatar). The home sends the account avatar (or
    size 0 if unset) to friends when they come online and whenever the avatar
    changes. Before applying an `Avatar` wish, the home fetches the blob from
    the device.

## Files

The raw bytes of a file form a *blob*, identified by the SHA-256 hash (blob
ID). Events reference blobs by ID instead of embedding file data. File
transfers are only supported in friend chats.

-   **From a device**: the device stores the file locally and writes a `File`
    event with `incoming: false`, no `file_id`, and the `blob` ID (acting as
    both message and send intent). The home fetches the blob if needed, sends
    the file once the friend is online, and records `FileEnded`. If the device
    no longer holds the blob, the transfer fails. Before `FileEnded` is
    written, any device may cancel the transfer via `FileAnswered`; the home
    then aborts fetching or sending and marks it failed.
-   **From a friend**: the home writes a `File` event with `incoming: true` and
    accepts the transfer once a device sends `FileAnswered` (or immediately if
    configured on the home). Devices automatically accept files up to their
    configured auto-accept limit whenever no `FileAnswered` or `FileEnded`
    exists yet.
-   **Through the home**: the home stores completed files and records the blob
    ID in `FileEnded`.
-   **To a device**: devices fetch the blob ID recorded in `File` or
    `FileEnded`. bTox automatically fetches files up to the auto-accept limit,
    fetches accepted files immediately, and fetches larger files on demand.
    Devices also fetch blobs referenced by `Avatar` facts.

Blob transfers work in either direction within a session:

1.  Send `WantBlob[blob]` to request a blob.
2.  The other side answers with a Tox file transfer of kind 176, file ID = blob
    ID, size = blob size, or `NoBlob[blob]`.
3.  The receiver only accepts blobs requested from that friend and may seek to
    resume an interrupted transfer. After downloading, the receiver verifies
    the SHA-256 hash. A hash mismatch discards the data and behaves like
    `NoBlob`.

If a session disconnects mid-transfer, we request the blob again in the next
session.

## Calls

The home accepts incoming Tox calls and relays them to whichever device
answers. While ringing, every device in session sees `Call(Ringing)`. When a
device answers or places a call, it sends `Call[friend, Connect]`; the home
answers or initiates the friend call, calls that device via toxav, and relays
audio/video frames between the two calls until either side hangs up. Once
answered, the fact changes to `Answered` so other devices stop ringing, and the
home records `Call` and `CallEnded` in the friend chat. Re-encoding at the home
adds one codec cycle of latency and CPU overhead.

## Waking devices

A phone that goes offline while closed can register a Web Push endpoint
(RFC 8030) from a push service such as a UnifiedPush distributor. It publishes a
`PushEndpoint` event containing the `url`, the uncompressed 65-byte P-256 public
`key`, and the 16-byte `auth` secret. Publishing an empty `url` unregisters the
endpoint.

The home wakes a device for the events a person wants to hear about:
`Received`, `ReceivedPrivately`, `File` and `Call` with `incoming`,
`FriendRequest` and `ChatInvite`. For each device with an endpoint, it keeps a
list of these events, without those from muted chats. An event stays on the list
until one of these things happens:

-   The device confirms the event (see the session below).
-   A `Read` message marks the chat read up to this event (friend requests and
    invites still require an explicit answer).
-   The user answers or declines it. If nobody answers a call, we replace it by
    the `CallEnded` event and push that as a missed call.
-   The user mutes or leaves the chat.
-   The push service accepts a push with the event.
-   The event becomes older than 24 hours.

An event is due immediately unless the device is currently in a session, in
which case we wait 10 seconds because Tox can take up to half a minute to
detect a dead connection. We also defer pushes by 10 seconds if the user was
active on the home or another device within the last 5 minutes, and whenever a
device starts a session all of its queued events wait 10 seconds.

Once an event becomes due, we send one push containing all queued events for
that chat (grouping invites under the chat with the inviting friend).

-   We allow at most one in-flight push per device at a time and pause 5
    seconds after each accepted push, because push services can drop pushes
    sent too close together.
-   After each push, per-chat backoff doubles starting at 10 seconds (10s, 20s,
    40s, ...) up to 1 minute for friends and 15 minutes for groups and friend
    requests. Backoff resets to 10 seconds whenever the user reads the chat or
    the device confirms an event in it.
-   Calls take priority over messages and only wait for earlier calls in the
    same chat.
-   If there is no answer within 30 seconds, the push has failed. We then wait
    for 1 minute before the next push to this device. With more failures, this
    grows to 2, 4, 8 and 15 minutes. If the answer has a `Retry-After`, we use
    that instead, but never more than a day.
-   HTTP 404 and 410 mean the endpoint is no longer valid, so we stop using it
    until the device reconnects or publishes a new endpoint.
-   We send push requests with `TTL: 86400` and `Urgency: high`.
-   We encrypt the payload with RFC 8291 (`aes128gcm`, single record). It's
    empty unless the device asks for a `Preview`. If the operating system allows
    it, devices drop pushes that they can't decrypt.

We only keep the list in memory. If the home restarts, it forgets about waiting
events. Devices get them in the next session.

After waking up, the device stays online until it catches up with the home (see
the session protocol below) and displays new events normally. Late confirmation
can occasionally wake a device that already received the events, in which case
it simply finds nothing new.

### Previews

Some phones don't start the app for a push. For those, the push itself can
contain the new messages:

```
Preview = [account: bin, graph: bin, event: bin, chat: str, lines: [Line],
           unread: uint]
Line    = [kind: uint, sender: str, text: str, time: int, video: bool]
```

-   `graph` is the chat, or the account graph for a `FriendRequest`. We also
    need the `account`, because all accounts in a group have the same graph.
-   `event` is the ID of the newest event in the push.
-   `chat` is the name of the friend or group. It's empty for a `FriendRequest`.
-   `lines` lists the events from oldest to newest, where `kind` is the content
    tag. Missed calls use the `CallEnded` tag together with the original call
    `time` and `video` flag.
-   `text` contains the unquoted message text or the file/group name (empty for
    calls; actions use `* <name> <message>`).
-   `sender` is empty for friends and for actions.
-   `unread` counts total unread messages across the account, excluding muted
    chats.

The record to encrypt always has 2048 bytes: the preview, the delimiter (2) and
zeros. This hides the length of the messages. We cut names to 128 bytes. If the
preview is still too long, we leave out the oldest lines. If the newest line is
too long by itself, we cut its text. We never split a character.

## Transport

### Packets

All sync traffic uses Tox custom lossless packet `0xb0` (176). Because
lossless packets are already reliable and ordered per friend, this protocol
needs no sequence numbers, acknowledgements, or retransmissions.

```
[packet id: u8] [flags: u8] [payload: up to 1371 bytes]
```

In `flags`, bit 0 marks the final frame and bit 1 marks the first frame. We
reassemble a message from the payloads between a first frame and a final frame,
and any new first frame discards partial frames from an interrupted message.
Because only one message is sent at a time per connection, we do not need
reassembly IDs.

Example: `Hello[version: 1, features: 1]` is `b0 03 92 00 92 01 01`. Both
implementations test against these bytes.

### Back-pressure

Each connection has a frame FIFO. On `SENDQ` from
`tox_friend_send_lossless_packet`, sending pauses until the next
`tox_iterate`. On disconnect the queue is dropped and the session restarts on
reconnect.

### Limits

We enforce these size limits before decoding and drop any oversized message
together with all of its remaining frames.

| Limit | Value |
|---|---|
| Message | 1 MiB |
| Event | 64 KiB |
| Avatar | 64 KiB |
| Events per `Events` | Whatever fits in one message |

Respond to at most the first 64 hashes in a `Want` message.

## Sync protocol

Each session message is `[tag: uint, ...fields]`, one framed message.

| Tag | Message | Meaning |
|---|---|---|
| 0 | `Hello[version: uint, features: uint]` | First message from both sides |
| 1 | `Summary[[graph: bin, digest: bin]]` | Per graph, SHA-256 of its sorted heads |
| 2 | `Heads[graph: bin, heads: [bin]]` | The sender's heads of one graph |
| 3 | `Want[hashes: [bin]]` | Send me these events |
| 4 | `Events[events: [bin]]` | Encoded events, as stored |
| 5 | `History[graph: bin, before: [bin], limit: uint]` | Send up to `limit` ancestors of `before`, newest first |
| 6 | `WantBlob[blob: bin]` | Send me this blob as a file transfer |
| 7 | `NoBlob[blob: bin]` | I don't hold this blob |
| 8 | `Facts[facts: [[Subject, Value]], all: bool]` | Live facts, never stored; `all` replaces all sent before; `Present(false)` drops a subject's live facts |
| 9 | `Call[friend: bin, action: CallAction]` | From a device: `[0, video: bool]` connects it to the friend's call, answering or placing it; 1 hangs up or declines |
| 10 | `Read[[graph: bin, rank: uint, event: bin]]` | Highest read `(rank, event)` per conversation, merged monotonically by `max(rank, event)` on both sides |

Session:

1.  Both sides send `Hello` upon coming online before any other message, and
    again if offered features change. Either `Hello` may arrive first. If a
    device sends a repeated `Hello`, the home replies with another `Hello` (in
    case the device restarted before Tox noticed); devices do not reply to
    `Hello`. The `features` bitmask assigns bit 0 to account sync, and we
    preserve and ignore unknown bits.
2.  Both sides send `Summary` listing all local graphs and `Read` with any
    local read markers (chunked `<= 64 KiB` if needed). The home also sends
    `Facts` with `all` set to true (split into `<= 64 KiB` chunks if needed,
    with `all` true on the first chunk and false on subsequent chunks).
3.  Upon receiving a `Summary`, we reply with `Heads` for every local graph
    with a different or missing digest. Remote-only graphs are advertised when
    the peer answers our `Summary`.
4.  Send `Want` for missing heads and then for missing parents of received
    events. Continue until the account graph is complete and each conversation
    graph reaches the desired history depth.
5.  Once synced, we push newly written events via `Events`, and any unknown
    parent triggers a `Want`.
6.  Devices confirm each `Events` message by persisting the events first and
    then sending `Heads` for every affected graph alongside any other replies.
    The home considers an event confirmed once a device's `Heads` include that
    event or a descendant of it, or when a matching `Summary` digest covers the
    entire graph. If a device stops before persisting received events, it never
    confirms them.

We consider a device caught up once it has received everything the home held at
the start of the session: it has received the home `Summary`, received `Heads`
for every graph where the summaries differed, stored every head named in those
messages, and has no in-flight requests left.

A replica may keep conversation graphs partial (storing only heads and recent
events) and fetch older messages with `History` on scroll-back. Replicas use
`History` instead of sending a separate `Want` per parent to fill gaps until
the account graph is complete and each conversation connects to existing local
events. When a replica already holds older heads in a graph below a gap, it
bounds the `History` `limit` by the rank difference to avoid re-fetching
already-stored history. Initial conversation paging (`History` of 50 events)
only runs for conversations newly discovered in the session that have missing
parents.

The home processes requests in order, and a replica keeps at most one request
in flight per graph. After sending a `History` or `Want`, the replica appends a
sentinel `Want` for the highest-ranked event involved (which it already
stores). Receiving that sentinel tells the replica that all preceding replies
have finished, at which point it may issue further requests for that graph.

In a session a replica asks for the ancestors of an event once, and for an
event by ID once. A `History` starts from events with none of their parents.
The missing parents of other events are asked for by ID, and so are parents
that a `History` didn't bring.

If a device writes an allowed event that the home can never execute, the home
accepts the event and records a `Refused` event in the same graph. Subsequent
device events continue building on the refused event so no history is lost, and
devices display the refusal reason. If the home merely cannot execute an event
yet (such as sending a message or file to a temporarily disconnected or kicked
chat), the event waits across restarts until the home rejoins. Events of kinds
that devices are not permitted to write are still dropped.

A read marker covers all events of that rank or lower. The home can have newer
messages than the device that sends a marker. The chat then stays unread on the
home. Both sides store the markers, so they also know them after a restart.

At the start of a session, the replica asks about every graph with a gap.
After a restart in the middle of a catch-up it may hold all heads already.
Then nothing in the session would make it ask.

## Storage

-   **toxxi**: `events.log`, append-only records
    `[length: u32 big-endian][event]`. A record cut short by a crash is dropped
    on start. Events are flushed to disk before being sent to devices, so a
    crash cannot leave a device holding a home event that the home lost. The
    home only accepts events authored by the sending device. Conversations are
    rebuilt from the log at startup.
    `state.json` keeps everything else but messages: the profile, friends,
    conversations (peers, topic, ignored peers), pending requests and invites,
    file transfers, console, Tox logs, windows, input history and log filters.
    `read_marks.bin` has the read markers.
    Snapshots are deferred. Blobs, avatars included, are in `blobs/`,
    named by hex ID; received files are also in the downloads directory.
-   **bTox**: a linked account is a profile with a `home` device. Events are
    stored in `sync_events` (`profile`, `id`, `graph`, `rank`, `bytes`), and
    read markers in `chat_reads`. Live facts are stored in `live_facts`, which
    local Tox profiles populate in the same way.
    Chats and messages are derived from them when shown, not copied into
    bTox's own contacts and messages. Backups leave them out. Blobs are
    attachments, except avatars, which are in `avatars`; sent and fetched
    files are in `transfers`.

## Encoding

msgpack as written by `tox-proto` (`tox-proto/encoding.md`). Rust derives the
codec, while the Dart codec in bTox follows the same rules by hand:

-   Structures and tuples are arrays in field order.
-   We encode enum values as `[tag, [fields]]`, `[tag, field]` for a single
    field, or a bare tag when fieldless, using the tag numbers in the tables
    above.
-   An optional is `[]` when absent, `[value]` when present.
-   Byte strings are `bin`, text is `str`.
-   An event is `[version, event]`, read exactly: trailing bytes are an error.
-   New fields are always appended with `#[tox(default)]`. Readers supply
    defaults when new fields are absent and skip unknown trailing fields. A
    single-field variant cannot gain fields, so adding a field requires a new
    tag. Unknown tags are preserved verbatim.
-   `#[tox(lenient)]` enums (such as `Setting`) wrap each variant payload in an
    array. If decoding the payload fails, the reader falls back to the unknown
    variant and preserves the original bytes.
-   Skipping a value runs iteratively without recursion and never allocates
    memory based on untrusted length prefixes.

The cases in `sync/conformance` are checked against both implementations.

## Security

-   Only allowlisted device keys are offered sync. Sync messages from any
    friend are decoded (bounded, non-recursive); from keys not allowed, only
    `Hello` is acted on.
-   Sync only updates the device list via `Device` and `DeviceGone` events from
    a linked device (never removing the home).
-   The home accepts only events authored by that device for device-writable
    kinds: in account conversations, `Send`, `SendPrivately`, `FileAnswered`,
    and `File` (with a blob to send), plus `Send`, `SendPrivately`, and `File`
    in past chats; in the account graph, `ReadUpTo`, `MergeChat`, `RelayBot`,
    `Setting` and `ClearSetting` (for the account or conversations),
    `WantFriend` and `UnwantFriend` (excluding linked device keys),
    `AnswerInvite` (for a pending invite), `Want` (for allowed wishes),
    `Device`, `DeviceGone`, `NewChat`, `JoinChat`, `InviteToChat` (for
    current chats), and `PushEndpoint` (for the device itself). The home
    records everything else itself.
-   The home accepts a device event only once all parent events exist locally,
    processing lower ranks first. Parentless events are valid only at rank 0.
    We still store account events referencing deleted chats without effect so
    the graph has no gaps.
-   Removing a device terminates the active session and rejects future
    connections. No key rotation is needed because Tox encrypts traffic per
    friend. Only devices with `preview` need a new push key, because the removed
    device can encrypt any text for the old one.
-   We do not sign individual events; replicas trust events relayed by the home.
-   Check all size limits before decoding or storing data.
-   We accept a blob transfer only from the friend we requested it from and
    only if the blob ID matches the request.
-   Because any friend can send an avatar, clients must enforce a pixel limit
    when decoding avatar images.
-   When `preview` is disabled, pushes carry no payload and no event data
    leaves Tox (even if a device key is later compromised). When `preview` is
    enabled, encrypted names and messages pass through the push service; it
    cannot decrypt them, but an attacker who logs pushes and later steals the
    push key could. To limit exposure, devices should rotate the push key daily
    when used and delete the previous key a day later.
-   The push service still observes push timing, frequency, and the endpoints
    involved. Devices that want to avoid leaking this metadata can omit
    `PushEndpoint` and sync only while open or online.
-   Anyone who learns an endpoint URL can send push requests to it. Devices
    that can drop undecryptable pushes will ignore them; other phones may
    display a blank notification.
-   Nothing is encrypted at rest. Group passwords (kept facts, invite answers)
    are in plaintext in the account graph on every device and in `events.log`.

