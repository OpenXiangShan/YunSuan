package yunsuan.vector.lowparith

import chisel3._
import chisel3.util._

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
  io.out.bits.active := RegEnable(stageActive, advance)
  io.out.bits.tag := RegEnable(stageTag, advance)
  val flags = Wire(Vec(lanes, UInt(5.W)))

  for (i <- 0 until lanes) {
    val lane = Module(new SharedBF16Lane)
    lane.io.fire := accept && request.active(i)
    lane.io.mul := request.mul
    lane.io.a := request.a(i)
    lane.io.b := request.b(i)
    io.out.bits.result(i) := RegEnable(lane.io.result, advance)
    flags(i) := Mux(stageActive(i), lane.io.flags, 0.U)
  }
  io.out.bits.flags := RegEnable(flags.reduce(_ | _), advance)
}

/** Add and multiply both deliver a 16-bit magnitude with an associated
  * exponent to the shared normalization, RNE and exception stage.
  */
private class SharedBF16Lane extends Module {
  val io = IO(new Bundle {
    val fire = Input(Bool())
    val mul = Input(Bool())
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
  val signsDiffer = a(15) ^ b(15)
  val invalidOperation = Mux(io.mul, (aInf && bZero) || (bInf && aZero), aInf && bInf && signsDiffer)
  val invalid = RegEnable((aNaN && !fa(6)) || (bNaN && !fb(6)) || invalidOperation, io.fire)
  val nan = RegEnable(aNaN || bNaN || invalidOperation, io.fire)
  val inf = RegEnable(aInf || bInf, io.fire)

  val sigA = Cat(ea.orR, fa)
  val sigB = Cat(eb.orR, fb)
  val expA = Mux(ea.orR, ea, 1.U)
  val expB = Mux(eb.orR, eb, 1.U)
  val aBigger = a(14, 0) >= b(14, 0)
  val high = Mux(aBigger, sigA, sigB)
  val low = Mux(aBigger, sigB, sigA)
  val highExp = Mux(aBigger, expA, expB)
  // Decode the signed exponent gap in parallel with significand ordering.
  // abs(gap) >= 14 leaves at most the jam bit of the smaller operand.
  val gap = expA.zext - expB.zext
  val shifts = (0 until 14).map { d =>
    val hit = if (d == 0) gap === 0.S else gap === d.S || gap === (-d).S
    val shifted = Cat(low, 0.U(7.W)) >> d
    val lost = if (d > 7) low(d - 8, 0).orR else false.B
    hit -> (shifted | lost).pad(15)
  }
  val far = gap >= 14.S || gap <= (-14).S
  val lowJam = Mux1H(shifts :+ (far -> Cat(0.U(14.W), low.orR)))

  // The larger operand ends in seven zeros. Only a nonzero low remainder
  // can borrow across this boundary; addition never carries across it.
  val upper = lowJam(14, 7)
  val lower = lowJam(6, 0)
  val difference = high + ~upper + !lower.orR
  val top = Mux(signsDiffer, difference, high +& upper)
  val sum = Cat(top, Mux(signsDiffer, -lower, lower))
  val magnitude = RegEnable(Mux(io.mul, sigA * sigB, sum), io.fire)
  val baseExponent = RegEnable(Mux(io.mul,
    (expA +& expB).zext - 126.S(11.W), (highExp +& 1.U).zext), io.fire)
  val cancel = signsDiffer && a(14, 0) === b(14, 0)
  val sign = RegEnable(Mux(io.mul, signsDiffer, !cancel && Mux(aBigger, a(15), b(15))), io.fire)
  val zero = !magnitude.orR

  val leadingZeros = PriorityEncoder(Reverse(magnitude))
  val norm = (magnitude << leadingZeros)(15, 0)
  val exponent = baseExponent - leadingZeros.zext
  // For a subnormal the left normalization and the subsequent right shift
  // cancel to a net shift of baseExponent - 1. Place the binary point eight
  // bits higher so even the guard at baseExponent = -7 needs only a left shift.
  val subnormal = baseExponent <= leadingZeros.zext
  val belowGuard = baseExponent < (-7).S
  val window = (magnitude << (baseExponent + 7.S).asUInt(4, 0))(23, 0)
  val subSig = Mux(belowGuard, 0.U, window(23, 15))
  val sig = Mux(subnormal, subSig, norm(15, 7))
  val sticky = Mux(subnormal, belowGuard || window(14, 0).orR, norm(6, 0).orR)
  val guard = sig(0)
  val rounded = sig(8, 1) +& (guard && (sticky || sig(1)))
  val roundedExponent = Mux(subnormal,
    rounded(7).asUInt.zext, exponent + rounded(8).asUInt.zext)
  // At exponent 254 an all-ones significand plus guard rounds up even at a tie.
  val overflow = exponent >= 255.S || (exponent === 254.S && norm(15, 7).andR)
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
