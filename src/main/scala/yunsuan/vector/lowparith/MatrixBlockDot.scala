package yunsuan.vector.lowparith

import chisel3._
import chisel3.util._

object BlockDotFormat extends ChiselEnum {
  val mxInt4, mxE2M3, mxE3M2 = Value
}

class BlockDotCommand extends Bundle {
  val format = BlockDotFormat()
  val scaleA, scaleW = UInt(8.W)
  val seed = UInt(32.W)
}

class BlockDotBeat(val lanes: Int) extends Bundle {
  // FP6 operands use one byte per lane; INT4 operands use one nibble.
  val a = UInt((8 * lanes).W)
  val w = UInt((8 * lanes).W)
  val mask = UInt(lanes.W)
}

/** One command owns all following beats through the G32 boundary.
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

  // Integer unit is 2^-8 for a product. All legal G32 partial sums fit
  // exactly in 24 signed bits (the largest magnitude is 32 * 28^2 * 256).
  val idle :: collect :: drain :: normalizeDot :: scaleFirst :: scaleSecond :: scaleRound :: alignSeed :: addSeed :: normalizeSeed :: packSeed :: result :: Nil = Enum(12)
  val state = RegInit(idle)
  val command = RegEnable(io.cmd.bits, io.cmd.fire)
  val remaining = Reg(UInt(log2Ceil(32 / lanes + 1).W))
  val total = Reg(SInt(24.W))
  val value = Reg(UInt(32.W))
  val flags = Reg(UInt(5.W))
  io.cmd.ready := state === idle && !io.flush
  io.in.ready := state === collect && !io.flush
  io.out.valid := state === result && !io.flush
  io.out.bits.data := value
  io.out.bits.fflags := flags

  when(io.cmd.fire) {
    remaining := (32 / lanes).U
    total := 0.S
    flags := 0.U
    state := collect
  }
  val int4 = command.format === BlockDotFormat.mxInt4
  val e2 = command.format === BlockDotFormat.mxE2M3
  def operand(bits: UInt, i: Int): (Bool, UInt, UInt) = {
    val byte = bits(8*i+7, 8*i)
    val nibble = bits(4*i+3, 4*i)
    val exp = Mux(e2, byte(4,3), byte(4,2))
    val sig = Mux(e2, Cat(exp.orR, byte(2,0)), Cat(exp.orR, byte(1,0)))
    // In units of 1/16: E2M3 sig << max(exp,1); E3M2 sig << (max(exp,1)-1).
    val shift = Mux(int4, 4.U, Mux(exp.orR, exp, 1.U) - !e2)
    (Mux(int4,nibble(3),byte(5)), Mux(int4,Mux(nibble(3), -nibble, nibble),sig), shift)
  }
  def validAfter(fire: Bool): Bool = RegNext(fire && !io.flush, false.B)
  val decoded = validAfter(io.in.fire)
  val shifted = validAfter(decoded)
  val summed = validAfter(shifted)
  val lastDecoded = validAfter(io.in.fire && remaining === 1.U)
  val lastShifted = validAfter(lastDecoded)
  val lastSummed = validAfter(lastShifted)
  val terms = (0 until lanes).map { i =>
    val (as, a, ax) = operand(io.in.bits.a, i)
    val (bs, b, bx) = operand(io.in.bits.w, i)
    val product = RegEnable(a*b, io.in.fire)
    val shift = RegEnable(ax +& bx, io.in.fire)
    val negative = RegEnable(as ^ bs, io.in.fire)
    val enabled = RegEnable(io.in.bits.mask(i), io.in.fire)
    // Each absolute product is at most (28 * 16)^2 = 200704.
    val magnitude = (product << shift)(17,0).zext
    RegEnable(Mux(!enabled, 0.S, Mux(negative, -magnitude, magnitude)), decoded)
  }
  val beatSum = RegEnable(VecInit(terms).reduceTree(_ +& _), shifted)
  when(io.in.fire) {
    remaining := remaining - 1.U
    when(remaining === 1.U) { state := drain }
  }
  when(summed) { total := total + beatSum }
  when(lastSummed) { state := normalizeDot }

  val absDot = Mux(total < 0.S, -total, total).asUInt
  val dotLeading = PriorityEncoder(Reverse(absDot))
  when(state === normalizeDot) {
    val exp = 142.U(8.W) - dotLeading  // 127 + 23 - 8
    value := Mux(absDot.orR, Cat(total < 0.S, exp, (absDot << dotLeading)(22,0)), 0.U)
    state := scaleFirst
  }

  // Scaling by UE8M0 changes only the exponent unless the result is subnormal.
  // Round after EACH scale, including a first multiply that overflows/underflows.
  val code = Mux(state === scaleFirst, command.scaleA, command.scaleW)
  val firstScale = Reg(Bool())
  val exponent = value(30,23)
  val sig = Cat(exponent.orR, value(22,0))
  val leading = PriorityEncoder(Reverse(sig))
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
    state := scaleRound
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
      flags := flags | Cat(0.U(2.W), overflow, scaleNX && !scaleRounded(23), overflow || scaleNX)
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
    state := addSeed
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
