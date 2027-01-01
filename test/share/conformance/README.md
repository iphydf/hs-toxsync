# Share conformance cases

These test vectors define the expected outputs of every `Tox.Share`
implementation for group file transfers. We use `hs-toxsync` as the reference
implementation. To bless expected outputs after adding case inputs, run:

```
BLESS=1 bazel run //hs-toxsync:testsuite -- --match /Tox.Share.Conformance/
prettier --write hs-toxsync/test/share/conformance/*.json
```

Review the generated diff before committing.

We run these cases in `Tox.Share.ConformanceSpec` (`hs-toxsync`) and
`ShareConformanceTest` in the `sync` library of `jvm-toxcore-c` (copied via
`tools/update-share-conformance`).

## Values

- Bytes and file IDs use lowercase hex, and file kinds are plain integers.
- Packets are encoded as `{"tag": fields}` using `Tox.Share.Packet` tags and
  field names in `snake_case` (`request`, `init`, `init2`, `init_ack`, `data`,
  `data_ack`, `message`, `have`, `bitset`, `have_all`, and `announce`).

## Files

- `codec.json` contains raw hex `bytes` cases. Blessing fills in the decoded
  value (`null` if rejected) and `round_trip` (`true` if re-encoding produces
  the exact original bytes). It covers `packets` (decoded on `public` or
  `private` `channel`), `infos` (including the SHA1 `id`), HS2 history
  `ranges`, and `logs` (skipping unreadable entries). The `chunk_sizes` list
  instead maps each file `size` to its computed `chunk_size`.
- `transfers.json` covers single-peer FT1 file transfers (see Transfers below).
- `swarm.json` covers the multi-peer SHA1 swarm (see Swarm below).

## Transfers

Each case starts with no active transfers and a maximum data payload of 1369
bytes per lossy packet. Every step runs at timestamp `at` (in seconds) and
performs a single action:

- `start` begins offering a file with the given `kind`, `id`, and `data`.
- `receive` feeds an incoming packet from the peer. If `seqs` (`[first, last]`)
  is given, we deliver a `data` packet for every sequence number in that range.
- `accept` or `decline` answers an offered transfer.
- `tick` advances timers (clients normally tick every few milliseconds).
- `leave` drops all state for a peer leaving the group.

Steps that include `out` verify emitted outputs in order:

- `{"send": packet}` for outgoing packets.
- `{"offered": {"transfer", "kind", "id", "size"}}` for incoming offers.
- `{"got": {"transfer", "offset", "data"}}` for delivered data (adjacent pieces
  from a single step are coalesced into one entry).
- `{"received": {"transfer", "ok"}}` and `{"sent": {"transfer", "ok"}}` report
  transfer completion.

`Tox.Share` deliberately diverges from upstream NGCFT1 in two ways, so other
NGCFT1 implementations should pass `codec.json` even if they fail parts of
`transfers.json`:

- Receiving transfers buffer at most 1024 out-of-order packets past a gap,
  leaving later packets unacked so the sender retransmits them.
- Receiving transfers time out if the sender goes silent for 30 seconds times
  the number of active transfers from that peer.

## Swarm

Each case starts with an empty swarm and named peers. Every step runs at
timestamp `at` (in seconds) and performs one action:

- We use `download` to request file `id` from `peer`, or `learn` to fetch
  metadata only.
- `fetch` starts downloading chunks for a hex-encoded `Info`, and `share`
  registers a complete local file for seeding.
- `pause` stops requesting chunks for a file.
- `heard` delivers a swarm `packet` from `peer`.
- `wants` queries what a `REQUEST` asks for, returning `{"id", "chunk"}`
  (`chunk` is `null` for metadata) or `null`.
- `offered` passes a transfer offer to the swarm and records whether we `take`
  it.
- `got` appends received data to an accepted transfer. `received` finishes the
  transfer with status `ok`.
- We use `tick` to advance scheduled announcements and requests, `joined` when
  a peer joins, and `leave` when a peer leaves.

Steps with `out` check emitted outputs in order: `{"send": {"peer", "packet"}}`,
`{"send_all": packet}`, `{"learned": {"id", "info"}}`,
`{"chunk": {"id", "index", "data"}}`, and `{"finished": {"id"}}`.

Because swarm chunk selection is randomised, implementations can legitimately
make different choices. These cases constrain the state so only one peer and
chunk choice is valid.
