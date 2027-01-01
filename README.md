# Tox account sync in Haskell

This library implements account synchronisation across a user's Tox devices. We
model an account as a graph of immutable, content-addressed events, derive
account state from that graph, and exchange missing events over Tox custom
lossless packets.

We validate the implementation against the conformance suite in
`test/conformance`. Every Tox.Sync implementation must pass these cases.
