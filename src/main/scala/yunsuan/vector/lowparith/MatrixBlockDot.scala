package yunsuan.vector.lowparith

import chisel3._
import chisel3.util._

object BlockDotFormat extends ChiselEnum {
  val mxInt4, mxE2M3, mxE3M2, nvFp4, mxFp4, mxInt4Q2, mxE5M2, mxE4M3 = Value
}

class BlockDotCommand extends Bundle {
  val format = BlockDotFormat()
  val scaleA, scaleW = UInt(8.W)
  val seed = UInt(32.W)
}

class BlockDotBeat(val lanes: Int) extends Bundle {
  // FP6 and FP8 use one byte per lane; INT4 and E2M1 use one nibble.
  val a = UInt((8 * lanes).W)
  val w = UInt((8 * lanes).W)
  val mask = UInt(lanes.W)
  // Assert on the final accepted beat. Holes in a mask do not end a group.
  val last = Bool()
}

/** One command owns one group (NVFP4: up to 16 elements, MX: up to 32).
  * Masked lanes contribute +0. Flush discards the block, result and flags.
  * Scale multiplies and the final addition each round independently to FP32.
  */
class MatrixBlockDot(val lanes: Int = 8) extends Module {
  require(lanes > 0 && 32 % lanes == 0)
  val io = IO(new Bundle {
    val cmd = Flipped(Decoupled(new BlockDotCommand))
    val in = Flipped(Decoupled(new BlockDotBeat(lanes)))
    val out = Decoupled(new Bundle {
      val data = UInt(32.W)
      val fflags = UInt(5.W)
    })
    val flush = Input(Bool())
  })

  // A finite E5M2 product is an integer multiple of 2^-32. A G32 sum
  // is bounded by 32 * 57344^2 < 2^37. Keep the dot exact even across
  // cancellation; narrow formats use the same tree with a 2^-8 unit.
  private val sumBits = 70
  val Seq(idle, collect, drain, finishDot, absDot, countZeros, shiftDot, roundDot,
    scaleFirst, scaleSecond, scaleRound, alignSeed, addSeed, normalizeSeed, packSeed, result) = Enum(16)
  val state = RegInit(idle)
  val command = RegEnable(io.cmd.bits, io.cmd.fire)
  val total = Reg(SInt(sumBits.W))
  val hasNaN, invalidProduct, positiveInf, negativeInf = Reg(Bool())
  val value = Reg(UInt(32.W))
  val flags = Reg(UInt(5.W))
  io.cmd.ready := state === idle && !io.flush
  io.in.ready := state === collect && !io.flush
  io.out.valid := state === result && !io.flush
  io.out.bits.data := value
  io.out.bits.fflags := flags

  when(io.cmd.fire) {
    total := 0.S
    hasNaN := false.B
    invalidProduct := false.B
    positiveInf := false.B
    negativeInf := false.B
    flags := 0.U
    state := collect
  }
  val q2 = command.format === BlockDotFormat.mxInt4Q2
  val int4 = command.format === BlockDotFormat.mxInt4 || q2
  val e2 = command.format === BlockDotFormat.mxE2M3
  val nv = command.format === BlockDotFormat.nvFp4
  val fp4 = nv || command.format === BlockDotFormat.mxFp4
  val e5 = command.format === BlockDotFormat.mxE5M2
  val fp8 = e5 || command.format === BlockDotFormat.mxE4M3
  def operand(bits: UInt, i: Int): (Bool, UInt, UInt) = {
    val byte = bits(8*i+7, 8*i)
    val nibble = bits(4*i+3, 4*i)
    val exp = Mux(fp8, Mux(e5, byte(6,2), byte(6,3)),
      Mux(fp4, nibble(2,1), Mux(e2, byte(4,3), byte(4,2))))
    val sig = Mux(fp4, Cat(exp.orR, nibble(0)), Mux(e2 || (fp8 && !e5),
      Cat(exp.orR, byte(2,0)), Cat(exp.orR, byte(1,0))))
    // Fractional bits per operand: 16 for FP8, 4 otherwise.
    val offset = Mux(fp8, Mux(e5, 0.U, 7.U), Mux(fp4, 3.U, e2.asUInt))
    val shift = Mux(int4, Mux(q2, 2.U, 4.U), Mux(exp.orR, exp - 1.U, 0.U) + offset)
    val sign = Mux(fp8, byte(7), Mux(int4 || fp4, nibble(3), byte(5)))
    (sign, Mux(int4, Mux(nibble(3), -nibble, nibble), sig), shift)
  }
  def validAfter(fire: Bool): Bool = RegNext(fire && !io.flush, false.B)
  val decoded = validAfter(io.in.fire)
  val lastDecoded = validAfter(io.in.fire && io.in.bits.last)
  val exceptional = Wire(Vec(lanes, UInt(4.W)))
  val terms = (0 until lanes).map { i =>
    val (as, a, ax) = operand(io.in.bits.a, i)
    val (bs, b, bx) = operand(io.in.bits.w, i)
    val active = io.in.bits.mask(i) && (if (i >= 16) !nv else true.B)
    val x = io.in.bits.a(8*i+6, 8*i)
    val y = io.in.bits.w(8*i+6, 8*i)
    val nan = Mux(e5, x > 124.U || y > 124.U, x.andR || y.andR)
    val invalid = e5 && (x === 125.U || y === 125.U ||
      (x === 124.U && !y.orR) || (y === 124.U && !x.orR))
    val inf = e5 && !nan && !invalid && (x === 124.U || y === 124.U)
    exceptional(i) := Mux(active && fp8, Cat(nan, invalid, inf && !(as ^ bs), inf && (as ^ bs)), 0.U)
    val magnitude = (a*b).zext
    val signed = RegEnable(Mux(!active, 0.S, Mux(as ^ bs, -magnitude, magnitude)), io.in.fire)
    val shift = RegEnable(ax +& bx, io.in.fire)
    RegEnable((signed << shift)(sumBits-1, 0).asSInt, decoded)
  }
  // Register each level. Flush also cancels in-flight valid/last markers.
  def reduce(xs: Seq[SInt], fire: Bool, last: Bool): (SInt, Bool, Bool) = {
    if (xs.length == 1) (xs.head, fire, last)
    else reduce(xs.grouped(2).map(pair => RegEnable(pair.head + pair.last, fire)).toSeq,
      validAfter(fire), validAfter(last))
  }
  val (beatSum, summed, lastSummed) = reduce(terms, validAfter(decoded), validAfter(lastDecoded))
  when(io.in.fire) {
    val ex = exceptional.reduce(_ | _)
    hasNaN := hasNaN || ex(3)
    invalidProduct := invalidProduct || ex(2)
    positiveInf := positiveInf || ex(1)
    negativeInf := negativeInf || ex(0)
    when(io.in.bits.last) { state := drain }
  }
  when(summed) { total := total + beatSum }
  when(lastSummed) { state := finishDot }

  // Unsigned E4M3 scales ignore bit 7. A G16 sum in quarter units fits
  // in 13 signed bits; both 4-bit scale significands still fit before RNE.
  def nvSig(s: UInt): UInt = Cat(s(6,3).orR, s(2,0))
  def nvExp(s: UInt): UInt = Mux(s(6,3).orR, s(6,3), 1.U)
  val nvProduct = RegEnable(nvSig(command.scaleA) * nvSig(command.scaleW), io.in.fire)
  val nvBias = nvExp(command.scaleA) +& nvExp(command.scaleW)
  val nvNaN = nv && (command.scaleA(6,0).andR || command.scaleW(6,0).andR)
  val invalidDot = invalidProduct || (positiveInf && negativeInf)
  val dotNaN = hasNaN || invalidDot || nvNaN
  // A zero NV scale can turn a negative, nonzero sum into -0.
  val dotSign = RegEnable(total < 0.S, state === finishDot)
  when(state === finishDot) {
    when(nv) { total := total(18,6).asSInt * nvProduct.zext }
    state := absDot
  }
  val magnitude = RegEnable(Mux(total < 0.S, -total, total).asUInt, state === absDot)
  val zeros = RegEnable(PriorityEncoder(Reverse(magnitude)), state === countZeros)
  val aligned = RegEnable((magnitude << zeros)(sumBits-1,0), state === shiftDot)
  when(state === absDot) { state := countZeros }
  when(state === countZeros) { state := shiftDot }
  when(state === shiftDot) { state := roundDot }
  when(state === roundDot) {
    val specialDot = dotNaN || positiveInf || negativeInf
    val inf = Cat(negativeInf, "h7f800000".U(31.W))
    val unitBias = Mux(nv, 174.U(8.W) + nvBias, Mux(fp8, 164.U(8.W), 188.U(8.W)))
    val guard = aligned(45)
    val sticky = aligned(44,0).orR
    val rounded = aligned(69,46) +& (guard && (sticky || aligned(46)))
    val exp = unitBias - zeros + rounded(24)
    val finite = Cat(dotSign, Mux(magnitude.orR, Cat(exp, rounded(22,0)), 0.U(31.W)))
    value := Mux(specialDot, Mux(dotNaN, "h7fc00000".U, inf), finite)
    flags := Cat(invalidDot, 0.U(3.W), !specialDot && (guard || sticky))
    state := Mux(nv, alignSeed, scaleFirst)
  }

  // Scaling by UE8M0 changes only the exponent unless the result is subnormal.
  // Round after EACH scale, including a first multiply that overflows/underflows.
  val code = Mux(state === scaleFirst, command.scaleA, command.scaleW)
  val firstScale = Reg(Bool())
  val exponent = value(30,23)
  val sig = Cat(exponent.orR, value(22,0))
  val leading = PriorityEncoder(Reverse(sig))
  // An ordinary FP32 number times a power of two needs no rounding if it
  // stays normal. Check BOTH intermediate exponents; a tiny or overflowing
  // first product cannot be recovered by applying the other scale early.
  val mxDelta = RegEnable((command.scaleA +& command.scaleW).zext - 254.S, state === finishDot)
  val expA = exponent.zext +& command.scaleA.zext - 127.S
  val expAW = exponent.zext +& mxDelta
  def normalExp(e: SInt): Bool = e > 0.S && e < 255.S
  val exactScales = exponent.orR && !exponent.andR && !command.scaleA.andR &&
    !command.scaleW.andR && normalExp(expA) && normalExp(expAW)
  val scaleExp = Reg(SInt(11.W))
  val scaleSig = Reg(UInt(24.W))
  val scaleSign = Reg(Bool())
  val special = Reg(Bool())
  val specialWord = Reg(UInt(32.W))
  when(state === scaleFirst || state === scaleSecond) {
    firstScale := state === scaleFirst
    scaleExp := Mux(exponent.orR, exponent, 1.U).zext +& code.zext - 127.S - leading.zext
    scaleSig := (sig << leading)(23,0)
    scaleSign := value(31)
    special := code.andR || !value(30,0).orR || exponent.andR
    specialWord := Mux(code.andR, "h7fc00000".U, value)
    when(state === scaleFirst && exactScales) {
      value := Cat(value(31), expAW.asUInt(7,0), value(22,0))
      state := alignSeed
    }.otherwise { state := scaleRound }
  }

  def shiftJam(x: UInt, amount: UInt): UInt = {
    val w = x.getWidth
    val n = log2Ceil(w)
    val limited = amount.pad(n)(n-1,0)
    val shifted = x >> limited
    val discarded = (x & ~((Fill(w, 1.U(1.W)) << limited)(w-1,0))).orR
    Mux(amount >= w.U, x.orR.asUInt, shifted | discarded.asUInt)
  }
  val sub = scaleExp <= 0.S
  val scaleAligned = shiftJam(Cat(scaleSig, 0.U(3.W)), (1.S(11.W) - scaleExp).asUInt)
  val scaleRounded = scaleAligned(26,3) + (scaleAligned(2) && (scaleAligned(1,0).orR || scaleAligned(3)))
  val scaleNX = sub && scaleAligned(2,0).orR
  val overflow = scaleExp >= 255.S
  when(state === scaleRound) {
    val normalWord = Cat(scaleSign, scaleExp.asUInt(7,0), scaleSig(22,0))
    value := MuxCase(normalWord, Seq(
      special -> specialWord, overflow -> Cat(scaleSign, "h7f800000".U(31.W)),
      sub -> Cat(scaleSign, 0.U(7.W), scaleRounded)))
    when(!special) {
      // A power-of-two scale leaves the normalized FP32 significand exact.
      // An inexact subnormal shift is tiny even if RNE carries into minNormal.
      flags := flags | Cat(0.U(2.W), overflow, scaleNX, overflow || scaleNX)
    }
    state := Mux(firstScale, scaleSecond, alignSeed)
  }

  // FP32 RNE addition. Align the smaller magnitude with guard, round and
  // sticky bits; cancellation can expose low bits only for nearby exponents.
  val seed = command.seed
  val large = Mux(value(30,0) >= seed(30,0), value, seed)
  val small = Mux(value(30,0) >= seed(30,0), seed, value)
  def effectiveExp(x: UInt): UInt = Mux(x(30,23).orR, x(30,23), 1.U)
  def sigWithGRS(x: UInt): UInt = Cat(x(30,23).orR, x(22,0), 0.U(3.W))
  val outSign = Reg(Bool())
  val subtract = Reg(Bool())
  val sumExp = Reg(UInt(8.W))
  val bigSig = Reg(UInt(27.W))
  val smallSig = Reg(UInt(27.W))
  when(state === alignSeed) {
    val nan = (exponent.andR && value(22,0).orR) || (seed(30,23).andR && seed(22,0).orR)
    val oppositeInf = value(30,0) === "h7f800000".U && seed(30,0) === "h7f800000".U && (value(31) ^ seed(31))
    val invalid = oppositeInf || (seed(30,23).andR && seed(22,0).orR && !seed(22))
    special := large(30,23).andR
    specialWord := Mux(nan || oppositeInf, "h7fc00000".U, large)
    flags := flags | Cat(invalid, 0.U(4.W))
    outSign := large(31)
    subtract := large(31) ^ small(31)
    sumExp := effectiveExp(large)
    bigSig := sigWithGRS(large)
    smallSig := shiftJam(sigWithGRS(small), effectiveExp(large) - effectiveExp(small))
    // A finite value plus signed zero is exact. Opposite zero signs give +0.
    when(!seed(30,0).orR && !exponent.andR) {
      value := Cat(value(31) && (value(30,0).orR || seed(31)), value(30,0))
      state := result
    }.otherwise { state := addSeed }
  }
  val sum = Reg(UInt(28.W))
  when(state === addSeed) {
    sum := Mux(subtract, bigSig - smallSig, bigSig +& smallSig)
    state := normalizeSeed
  }
  val norm = Reg(UInt(27.W))
  val normExp = Reg(UInt(9.W))
  when(state === normalizeSeed) {
    val zeros = PriorityEncoder(Reverse(sum(26,0)))
    val shift = Mux(sumExp <= zeros, sumExp - 1.U, zeros)
    norm := Mux(sum(27), sum(27,1) | sum(0), (sum(26,0) << shift(4,0))(26,0))
    normExp := Mux(sum(27), sumExp +& 1.U, sumExp - shift)
    state := packSeed
  }
  when(state === packSeed) {
    val rounded = norm(26,3) +& (norm(2) && (norm(1,0).orR || norm(3)))
    val e = normExp + rounded(24)
    val ov = e >= 255.U
    val sign = outSign && (norm.orR || !subtract)
    val finite = Cat(sign, Mux(rounded(24,23).orR, e(7,0), 0.U(8.W)), rounded(22,0))
    value := Mux(special, specialWord, Mux(ov, Cat(sign, "h7f800000".U(31.W)), finite))
    when(!special) { flags := flags | Cat(0.U(2.W), ov, false.B, ov || norm(2,0).orR) }
    state := result
  }
  when(io.flush || io.out.fire) { state := idle }
}
