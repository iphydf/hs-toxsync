# To do

Issues we found in `solanaceae_ngc_ft1` (`1f4e8d7`) while porting it (should be
reported to Green-Sky).

- In CUBIC, the constant `0.4` is defined in packets while windows are measured
  in bytes, so cold windows grow roughly 1000x too slowly. We scale it by the
  segment size in `Tox.Share.Congestion`.
- In `FlowOnly::canSend` and `CUBIC::canSend`, the dither compares an unsigned
  random number against a negative difference. Because that condition always
  triggers whenever there is a remainder, the budget always rounds up by a
  whole segment. We replicate this behaviour for compatibility.
- `RecvSequenceBuffer` retains duplicate copies of already-delivered packets
  indefinitely, and stalled receives never time out.
- `NGCFT1::iteratePeer` does not retry `INIT` before the first `INIT_ACK`
  arrives because congestion control is not initialised yet.
- In `ngcext`, `0x90` is used for both `HAVE_ALL` and the two-byte packet
  prefix. Because one-byte IDs are parsed first, most two-byte packets end up
  decoded as `HAVE_ALL`.
