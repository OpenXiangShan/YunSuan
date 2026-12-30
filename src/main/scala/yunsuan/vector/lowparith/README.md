# Low-precision arithmetic units

The units in this package can be instantiated independently. All inputs are
logical elements or packed lane data. Instruction decode, operand hazards, VRF
access, tail merging, outstanding tags, and publishing a scale to multiple
consumers belong to the host.

| Unit | Input and result | Timing contract |
|---|---|---|
| `BF16Arithmetic` | Two BF16 vectors, add or multiply, lane mask and tag. Results are BF16. Only active lanes contribute flags. The existing BF16 adder supplies the add path. | Fixed two rising edges from sampling, one request per edge, flush kills in-flight work. |
| `PackedE4M3Product` | Sixteen packed E4M3FN pairs produce individual FP32 products; the host performs accumulation. | Sixteen-lane implementation accepts one group per edge when writeback is ready. |
| `MatrixBlockDot` | A command binds a format, two scale bytes and an FP32 seed. The following beats carry packed element pairs and active lanes. Returns one FP32 value and accrued flags for this block. | One block in flight. Each data handshake consumes up to `lanes` pairs, followed by scale application and an FP32 add. |

G32 uses UE8M0 scales for E2M1, signed INT4 (`mxInt4` = q, `mxInt4Q2` = q/4),
byte-padded FP6 E2M3/E3M2 and FP8 E4M3FN/E5M2. G16 NVFP4 uses E2M1 and
unsigned E4M3 scales (ignore bit 7). The low nibble comes first. Send
`ceil(K/lanes)` beats for the valid K of this group, masking unused pairs.
Assert `in.bits.last` on the final beat and hold it with the data until
accepted. The mask alone does not end a group. The exact finite sum rounds to
FP32, then scale A, scale W and seed are applied in order with FP32 RNE.
MX can skip both scale rounders only when the input and both intermediate
products are normal. A finite result plus a zero seed also has a short path.
Wait for `out.valid`; latency depends on the operands and the beat count.
For NVFP4 the intermediate products fit exactly. This is a block reduction;
it need not match an MMA that rounds in a different order.

### Reproduce

Run `bash scripts/test-lowp-arithmetic.sh` from the repository. It snapshots
this checkout's Scala sources and puts compiler/simulator products under
`LOWP_BUILD_ROOT` (default `/data/$USER/lowp-arithmetic-build`). Set
`LOWP_BF16_REPLAY_DIR` to the directory containing the optional Qwen and edge
vectors (`model.bin`, `edge.bin`) to include the full BF16 replay. The runner
accepts ScalaTest suite names. Tool installations can be set with `LOWP_JDK`,
`LOWP_VERILATOR` and `LOWP_MILL`.
