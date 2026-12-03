# Low-precision arithmetic units

The units in this package can be instantiated independently. All inputs are
logical elements or packed lane data. Instruction decode, operand hazards, VRF
access, tail merging, outstanding tags, and publishing a scale to multiple
consumers belong to the host.

| Unit | Input and result | Timing contract |
|---|---|---|
| `BF16Arithmetic` | Two BF16 vectors, add or multiply, lane mask and tag. Results are BF16. Only active lanes contribute flags. The existing BF16 adder supplies the add path. | Fixed two rising edges from sampling, one request per edge, flush kills in-flight work. |
| `PackedE4M3Product` | Sixteen packed E4M3FN pairs produce individual FP32 products; the host performs accumulation. | Sixteen-lane implementation accepts one group per edge when writeback is ready. |
| `MatrixBlockDot` | A command binds two UE8M0 scales and the previous FP32 sum. The following beats carry packed element pairs and active lanes. Returns one FP32 value and accrued flags for this block. | One block in flight. Each data handshake consumes up to `lanes` pairs, followed by scale application and an FP32 add. |

The G32 matrix dot accepts packed MXINT4 or byte-padded MXFP6 E2M3/E3M2.
It rounds the exact block sum to FP32, multiplies by each scale, then adds the
previous block's seed, with separate FP32 rounding at each step.

### Reproduce

Run `bash scripts/test-lowp-arithmetic.sh` from the repository. It snapshots
this checkout's Scala sources and puts compiler/simulator products under
`LOWP_BUILD_ROOT` (default `/data/$USER/lowp-arithmetic-build`). Set
`LOWP_BF16_REPLAY_DIR` to the directory containing the optional Qwen and edge
vectors (`model.bin`, `edge.bin`) to include the full BF16 replay. The runner
accepts ScalaTest suite names. Tool installations can be set with `LOWP_JDK`,
`LOWP_VERILATOR` and `LOWP_MILL`.
