package yunsuan.vector.lowparith

import chisel3._
import chisel3.util._

class E4M3ProductOperands extends Bundle {
  val a = UInt(128.W)
  val b = UInt(128.W)
  val active = UInt(16.W)
  val tag = UInt(8.W)
}

class E4M3ProductResult extends Bundle {
  val words = UInt(512.W)
  val active = UInt(16.W)
  val tag = UInt(8.W)
  val flags = UInt(5.W)
}

/** Exact E4M3FN x E4M3FN -> binary32. The only two NaN encodings are quiet. */
private class E4M3ProductLane extends Module {
  val io = IO(new Bundle {
    val a = Input(UInt(8.W))
    val b = Input(UInt(8.W))
    val enable = Input(Bool())
    val result = Output(UInt(32.W))
  })
  val ea = io.a(6, 3)
  val eb = io.b(6, 3)
  val p = RegEnable(Cat(ea.orR, io.a(2, 0)) * Cat(eb.orR, io.b(2, 0)), io.enable)
  val sign = RegEnable(io.a(7) ^ io.b(7), io.enable)
  val nan = RegEnable(io.a(6, 0).andR || io.b(6, 0).andR, io.enable)
  val exponentSum = RegEnable(Mux(ea.orR, ea, 1.U) +& Mux(eb.orR, eb, 1.U), io.enable)
  val leadingZeros = PriorityEncoder(Reverse(p))
  val normalized = (p << leadingZeros)(7, 0)
  // value = p * 2^(exponentSum - 20). Its leading one is in bit (7 - leadingZeros).
  val exponent = 114.U(8.W) + exponentSum - leadingZeros
  io.result := Mux(nan, "h7fc00000".U, Mux(!p.orR, Cat(sign, 0.U(31.W)),
    Cat(sign, exponent, normalized(6, 0), 0.U(16.W))))
}

/** The host issues 16 packed pairs and retires one 512-bit result. A narrower
  * bank saves the upper half of each operand and consumes it on the next step.
  */
class PackedE4M3Product(val lanes: Int) extends Module {
  require(Set(8, 16).contains(lanes))
  val io = IO(new Bundle {
    val flush = Input(Bool())
    val in = Flipped(Decoupled(new E4M3ProductOperands))
    val out = Decoupled(new E4M3ProductResult)
  })
  val valid = RegInit(false.B)
  val advance = !io.flush && (!valid || io.out.ready)
  val upper = if (lanes == 8) RegInit(false.B) else false.B
  io.in.ready := advance && !upper
  val issue = io.in.fire || (upper && advance)
  val bytes = lanes * 8
  def select(value: UInt, width: Int): UInt = if (lanes == 16) value else
    Mux(upper, RegEnable(value(2 * width - 1, width), io.in.fire), value(width - 1, 0))
  val a = select(io.in.bits.a, bytes)
  val b = select(io.in.bits.b, bytes)
  def holdMeta(value: UInt): UInt = if (lanes == 16) value else
    Mux(upper, RegEnable(value, io.in.fire), value)
  val active = RegEnable(holdMeta(io.in.bits.active), issue)
  val tag = RegEnable(holdMeta(io.in.bits.tag), issue)
  val live = RegEnable(select(io.in.bits.active, lanes), issue)
  val phase = RegEnable(upper, issue)
  if (lanes == 8) {
    when(io.flush) { upper := false.B }.elsewhen(advance) { upper := io.in.fire }
  }
  val issued = RegInit(false.B)
  when(io.flush) { issued := false.B }.elsewhen(advance) { issued := issue }
  val chunk = VecInit((0 until lanes).map { i =>
    val op = Module(new E4M3ProductLane)
    op.io.enable := issue
    op.io.a := a(8 * i + 7, 8 * i)
    op.io.b := b(8 * i + 7, 8 * i)
    Mux(live(i), op.io.result, 0.U)
  }).asUInt
  val finish = issued && (if (lanes == 8) phase else true.B)
  val words = if (lanes == 16) chunk else Cat(chunk, RegEnable(chunk, advance && issued && !phase))
  when(io.flush) { valid := false.B }.elsewhen(advance) { valid := finish }
  io.out.valid := valid && !io.flush
  io.out.bits.words := RegEnable(words, advance && finish)
  io.out.bits.active := RegEnable(active, advance && finish)
  io.out.bits.tag := RegEnable(tag, advance && finish)
  io.out.bits.flags := 0.U
}
