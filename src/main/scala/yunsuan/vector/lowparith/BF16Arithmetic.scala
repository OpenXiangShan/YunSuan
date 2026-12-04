package yunsuan.vector.lowparith

import chisel3._
import chisel3.util._
import yunsuan.vector.FloatAdderBF16Pipeline

/** Two edges from acceptance to output, II=1. RNE, gradual underflow,
  * canonical NaNs. The host reserves the return port and merges active lanes.
  * A flush discards all in-flight beats and suppresses same-cycle publication.
  */
class BF16Arithmetic(val lanes: Int = 4, val tagWidth: Int = 8) extends Module {
  require(lanes > 0 && tagWidth > 0)
  val io = IO(new Bundle {
    val flush = Input(Bool())
    val in = Flipped(Valid(new Bundle {
      val a = Vec(lanes, UInt(16.W))
      val b = Vec(lanes, UInt(16.W))
      val mul = Bool()
      val active = UInt(lanes.W)
      val tag = UInt(tagWidth.W)
    }))
    val out = Valid(new Bundle {
      val result = Vec(lanes, UInt(16.W))
      val flags = UInt(5.W)
      val active = UInt(lanes.W)
      val tag = UInt(tagWidth.W)
    })
  })
  val accept = io.in.valid && !io.flush
  val stageValid = RegNext(accept, false.B)
  val advance = stageValid && !io.flush
  val publish = RegNext(advance, false.B)
  io.out.valid := publish && !io.flush
  val request = io.in.bits
  val stageActive = RegEnable(request.active, accept)
  val stageTag = RegEnable(request.tag, accept)
  val stageMul = RegEnable(request.mul, accept)
  io.out.bits.active := RegEnable(stageActive, advance)
  io.out.bits.tag := RegEnable(stageTag, advance)
  val flags = Wire(Vec(lanes, UInt(5.W)))

  for (i <- 0 until lanes) {
    val a = request.a(i)
    val b = request.b(i)
    val add = Module(new FloatAdderBF16Pipeline())
    add.io.fire := accept && !request.mul && request.active(i)
    add.io.fp_a := a
    add.io.fp_b := b
    add.io.is_sub := false.B
    add.io.mask := true.B
    add.io.round_mode := 0.U
    add.io.op_code := 0.U
    add.io.fp_aIsFpCanonicalNAN := false.B
    add.io.fp_bIsFpCanonicalNAN := false.B
    add.io.maskForReduction := 0.U

    val mul = Module(new BF16Multiply)
    mul.io.fire := accept && request.mul && request.active(i)
    mul.io.a := a
    mul.io.b := b
    io.out.bits.result(i) := RegEnable(Mux(stageMul, mul.io.result, add.io.fp_c), advance)
    flags(i) := Mux(stageActive(i), Mux(stageMul, mul.io.flags, add.io.fflags), 0.U)
  }
  io.out.bits.flags := RegEnable(flags.reduce(_ | _), advance)
}

/** Stage one holds the exact 16-bit product. Stage two, before the caller's
  * return register, aligns to the normal or subnormal quantum and rounds once.
  */
private class BF16Multiply extends Module {
  val io = IO(new Bundle {
    val fire = Input(Bool())
    val a = Input(UInt(16.W))
    val b = Input(UInt(16.W))
    val result = Output(UInt(16.W))
    val flags = Output(UInt(5.W))
  })
  val a = io.a
  val b = io.b
  val ea = a(14, 7)
  val eb = b(14, 7)
  val fa = a(6, 0)
  val fb = b(6, 0)
  val aNaN = ea.andR && fa.orR
  val bNaN = eb.andR && fb.orR
  val aInf = ea.andR && !fa.orR
  val bInf = eb.andR && !fb.orR
  val aZero = !a(14, 0).orR
  val bZero = !b(14, 0).orR
  val invalidProduct = (aInf && bZero) || (bInf && aZero)
  val invalid = RegEnable((aNaN && !fa(6)) || (bNaN && !fb(6)) || invalidProduct, io.fire)
  val nan = RegEnable(aNaN || bNaN || invalidProduct, io.fire)
  val inf = RegEnable(aInf || bInf, io.fire)
  val zero = RegEnable(aZero || bZero, io.fire)
  val sign = RegEnable(a(15) ^ b(15), io.fire)
  val product = RegEnable(Cat(ea.orR, fa) * Cat(eb.orR, fb), io.fire)
  val eSum = RegEnable(Mux(ea.orR, ea, 1.U) +& Mux(eb.orR, eb, 1.U), io.fire)

  // q = product * 2^(eSum - 268). Normalize its leading one to bit 15.
  val leadingZeros = PriorityEncoder(Reverse(product))
  val norm = (product << leadingZeros)(15, 0)
  val exponent = eSum.zext - 126.S(11.W) - leadingZeros.zext
  // shift is 1..8 for normals/subnormals near the boundary. For shift >=9
  // the retained field and guard are zero; preserve the discarded bits in NX.
  val denormDistance = 1.S(11.W) - exponent
  val shift = Mux(exponent < 1.S, Mux(denormDistance >= 9.S, 9.U, denormDistance.asUInt(3, 0)), 0.U)
  val shifted = norm >> shift
  val discarded = ((~((~0.U(16.W)) << shift))(15, 0) & norm).orR
  val sticky = shifted(6, 0).orR || discarded
  val guard = shifted(7)
  val rounded = shifted(15, 8) +& (guard && (sticky || shifted(8)))
  val roundedExponent = Mux(exponent < 1.S,
    rounded(7).asUInt.zext, exponent + rounded(8).asUInt.zext)
  val overflow = roundedExponent >= 255.S
  val fraction = rounded(6, 0)
  val inexact = guard || sticky
  val finite = Cat(sign, roundedExponent.asUInt(7, 0), fraction)

  io.result := MuxCase(finite, Seq(nan -> "h7fc0".U,
    (inf || (!zero && overflow)) -> Cat(sign, "h7f80".U(15.W)),
    zero -> Cat(sign, 0.U(15.W))))
  val ordinary = !nan && !inf && !zero
  // Round at BF16 precision with unbounded exponent for the tininess test.
  // At biased exponent 0, 11111111.1... rounds to 1.0000000 at exponent 1
  // even at the exact tie (the retained significand is odd).
  val tiny = exponent < 0.S || (exponent === 0.S && !norm(15, 7).andR)
  io.flags := Cat(invalid, false.B, ordinary && overflow,
    ordinary && tiny && inexact, ordinary && (overflow || inexact))
}
