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
  val high = Cat(Mux(aBigger, sigA, sigB), 0.U(7.W))
  val low = Cat(Mux(aBigger, sigB, sigA), 0.U(7.W))
  val highExp = Mux(aBigger, expA, expB)
  val distance = highExp - Mux(aBigger, expB, expA)
  // Sticky bit participates in subtraction. Cancellation for exponent
  // distances 0 or 1 is exact because the significands have seven low zeros.
  val capped = Mux(distance >= 15.U, 15.U, distance(3, 0))
  val aligned = low >> capped
  val lost = ((~((~0.U(15.W)) << capped))(14, 0) & low).orR
  val lowJam = aligned | lost
  val sum = Mux(signsDiffer, high - lowJam, high +& lowJam)
  val magnitude = RegEnable(Mux(io.mul, sigA * sigB, sum), io.fire)
  val baseExponent = RegEnable(Mux(io.mul,
    (expA +& expB).zext - 126.S(11.W), (highExp +& 1.U).zext), io.fire)
  val cancel = signsDiffer && a(14, 0) === b(14, 0)
  val sign = RegEnable(Mux(io.mul, signsDiffer, !cancel && Mux(aBigger, a(15), b(15))), io.fire)
  val zero = !magnitude.orR

  val leadingZeros = PriorityEncoder(Reverse(magnitude))
  val norm = (magnitude << leadingZeros)(15, 0)
  val exponent = baseExponent - leadingZeros.zext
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
