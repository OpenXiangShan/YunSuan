package yunsuan.vector.lowparith

import chisel3._
import chisel3.util._
import yunsuan.VfmaOpCode
import yunsuan.fpulite.FloatFMA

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

  val idle :: collect :: startOp :: waitOp :: result :: Nil = Enum(5)
  val mulA :: mulW :: addSeed :: Nil = Enum(3)
  val state = RegInit(idle)
  val operation = Reg(UInt(2.W))
  val command = Reg(new BlockDotCommand)
  val remaining = Reg(UInt(log2Ceil(32 / lanes + 1).W))
  // FP6 operands are multiples of 2^-4. Keep the original 2^-18 product units.
  val total = Reg(SInt(44.W))
  val value = Reg(UInt(32.W))
  val flags = Reg(UInt(5.W))
  val scaleA = Reg(UInt(32.W))
  val scaleW = Reg(UInt(32.W))
  io.cmd.ready := state === idle && !io.flush
  io.in.ready := state === collect && !io.flush
  io.out.valid := state === result && !io.flush
  io.out.bits.data := value
  io.out.bits.fflags := flags

  // Convert each encoded scale exactly to its binary32 representation.
  def ue8m0(code: UInt): UInt = MuxCase(Cat(0.U(1.W), code, 0.U(23.W)), Seq(
    (code === 0.U) -> "h00400000".U, (code === 255.U) -> "h7fc00000".U))
  val cmd = io.cmd.bits
  when(io.cmd.fire) {
    state := collect
    command := cmd
    total := 0.S
    flags := 0.U
    remaining := (32 / lanes).U
    scaleA := ue8m0(cmd.scaleA)
    scaleW := ue8m0(cmd.scaleW)
  }

  def operand(bits: UInt, i: Int): (Bool, UInt, UInt) = {
    val byte = bits(8 * i + 7, 8 * i)
    val nibble = bits(4 * i + 3, 4 * i)
    val int4 = command.format === BlockDotFormat.mxInt4
    val e2 = command.format === BlockDotFormat.mxE2M3
    val exponent = Mux(e2, byte(4, 3), byte(4, 2))
    val fp6Sig = Mux(e2, Cat(exponent.orR, byte(2, 0)), Cat(exponent.orR, byte(1, 0)))
    val fp6Shift = Mux(exponent.orR, exponent, 1.U) +& Mux(e2, 5.U, 4.U)
    val magnitude = Mux(nibble(3), (~nibble).asUInt + 1.U, nibble)
    (Mux(int4, nibble(3), byte(5)), Mux(int4, magnitude, fp6Sig), Mux(int4, 9.U, fp6Shift))
  }

  val terms = (0 until lanes).map { i =>
    val (signA, sigA, shiftA) = operand(io.in.bits.a, i)
    val (signW, sigW, shiftW) = operand(io.in.bits.w, i)
    val magnitude = ((sigA * sigW) << (shiftA +& shiftW)).zext
    val signed = Mux(signA ^ signW, -magnitude, magnitude)
    Mux(io.in.bits.mask(i), signed, 0.S)
  }
  val beatSum = VecInit(terms).reduceTree(_ +& _)
  val sum = Wire(SInt(44.W))
  sum := total + beatSum

  // The smallest nonzero sum is 2^-18, so narrowing only needs normal FP32 RNE.
  def roundDot(x: SInt): (UInt, Bool) = {
    val negative = x < 0.S
    val abs = Mux(negative, -x, x).asUInt
    val width = abs.getWidth
    val leading = PriorityEncoder(Reverse(abs))
    val normalized = (abs << leading)(width - 1, 0)
    val guard = normalized(width - 25)
    val sticky = normalized(width - 26, 0).orR
    val kept = normalized(width - 1, width - 24)
    val rounded = kept +& (guard && (sticky || kept(0)))
    val exponent = (127 + width - 1 - 18).U(8.W) - leading + rounded(24)
    (Mux(abs.orR, Cat(negative, exponent, rounded(22, 0)), 0.U), guard || sticky)
  }
  val (rounded, inexact) = roundDot(sum)
  when(io.in.fire) {
    total := sum
    remaining := remaining - 1.U
    when(remaining === 1.U) {
      value := rounded
      flags := inexact.asUInt
      operation := mulA
      state := startOp
    }
  }

  // Share YunSuan's three-stage FP32 FMA. x * 1 + seed is one correctly
  // rounded addition, with the same signed-zero and NaN behavior as FP32 add.
  val fma = Module(new FloatFMA)
  val launch = state === startOp && !io.flush
  fma.io.fire := launch
  fma.io.fp_a := value
  fma.io.fp_b := MuxLookup(operation, "h3f800000".U)(Seq(mulA -> scaleA, mulW -> scaleW))
  fma.io.fp_c := command.seed
  fma.io.fp_format := 2.U
  fma.io.round_mode := 0.U
  fma.io.op_code := Mux(operation === addSeed, VfmaOpCode.vfmacc, VfmaOpCode.vfmul)
  fma.io.fp_aIsFpCanonicalNAN := false.B
  fma.io.fp_bIsFpCanonicalNAN := false.B
  fma.io.fp_cIsFpCanonicalNAN := false.B
  val issued = RegInit(0.U(3.W))
  issued := Mux(io.flush, 0.U, Cat(issued(1, 0), launch))
  when(launch) { state := waitOp }
  when(state === waitOp && issued(2)) {
    value := fma.io.fp_result(31, 0)
    flags := flags | fma.io.fflags
    operation := operation + 1.U
    state := Mux(operation === addSeed, result, startOp)
  }
  when(io.flush || io.out.fire) { state := idle }
}
