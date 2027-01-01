# Sync Scale & Behavioural Model

This document defines the behavioural invariants and scale scenarios we use to
model `Tox.Sync`. We test small, medium, and heavy accounts by varying
contacts, groups, peers, devices, history depth, and link churn.

We run these scenarios in `Tox.Sync.ScaleSpec` on small scales to assert
invariants on every test run. We also run them in
`//hs-toxsync/tools:sync-scale` across small, medium, and large configurations
to measure wire bytes, round trips, amplification, and execution time.

## Hard behavioural invariants

Every `Tox.Sync` implementation must uphold these invariants at all scales.

### Convergence and commutativity

Devices may write concurrently while offline or disconnect mid-sync. They must
still converge to the exact same `AccountState` and `displayOrder`, and
eventually reach `caughtUp == true`.

### Termination

Every sync session must terminate in a bounded number of rounds. It must not
enter infinite `Want`, `History`, or `Heads` loops.

### Zero in-session amplification

Within a single session, a replica may send `Want` for any event ID at most
once. It may also send `History` from any frontier event at most once.

### Message and event size ceiling

No encoded `SessionMessage` may exceed `maxMessage` (1 MiB). Likewise, no
encoded `Event` may exceed `maxEvent` (64 KiB). If a scenario produces an
oversized `Summary`, `Facts(all = true)`, or `Events` message, we treat it as a
protocol cliff to track and fix.

### Delta reconnect cost

Reconnecting an already-synced device after `k` new events should transfer
`O(k)` events. It should not re-page or re-transfer history that the device
already stores.

### Bounded wake alerts

`Wake` must handle bursty group traffic and unreliable push servers cleanly. It
must respect per-chat backoff, per-device retry backoff, and the `maxAlerts`
cap (128 events per chat).

## Named scenarios

| Scenario | What it models | Axes varied |
| --- | --- | --- |
| `fresh-pair` | Brand-new device connecting to a populated home | Chats (`C`), messages per chat (`H`), `$account` events (`A`) |
| `reconnect-delta` | Already-synced device reconnects after offline messages | Chats (`C`), offline delta (`K`) |
| `account-growth` | Fresh device pulling a long `$account` log and folding `accountOf` | `$account` events (`A`) |
| `large-facts` | Connect-time `Summary` + `Facts(all = true)` burst | Friends (`F`), groups (`G`), peers per group (`P`) |
| `multi-device-merge` | `D` offline devices writing concurrently in the same graph, then syncing | Devices (`D`), offline events per device (`M`) |
| `flapping-link` | Device disconnects every `N` messages mid-catchup and reconnects until `caughtUp` | Events (`H`), messages per burst (`N`) |
| `wake-storm` | `D` devices across `G` noisy groups with flaky push answers (`Failed`, `late`) | Devices (`D`), groups (`G`), events (`E`) |
| `diamond-dag` | Deep diamond DAG (`D` diamonds, `2*D + 1` nodes) synced & walked by `displayOrder`/`ancestors`/`reaches` | Diamond depth (`D`) |
| `cold-fold` | Cold-load `N` encoded events from scratch, fold `accountOf`, and compute `displayOrder` | Total events (`N`: 1k / 10k / 50k) |
| `share-swarm` | 1 seeder + `P` peers downloading a shared file via `Tox.Share` with 2% lossy packet loss | Peers (`P`), file size |

## Metrics collected

| Metric | Description |
| --- | --- |
| `wire_bytes` | Total encoded `SessionMessage` bytes (plus framed packet count). |
| `max_msg` | Largest single encoded `SessionMessage` in bytes (checked against 1 MiB `maxMessage`). |
| `rounds` | Session message exchange rounds needed to reach `caughtUp`. |
| `msgs` | Total `SessionMessage`s exchanged. |
| `events_sent` / `dup_events` | Total event payloads sent and how many were duplicates. |
| `heads_msgs` | Number of `Heads` messages sent (including confirmations). |
| `time_ms` | Wall-clock execution time for the scenario in milliseconds. |
