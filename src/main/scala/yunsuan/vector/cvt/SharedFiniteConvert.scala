package yunsuan.vector.cvt

import chisel3._
import chisel3.util._

/** E2M1 and matrix formats share a finite-format RNE datapath. When e2m1 is true, mode 0 encodes and mode 2 decodes.
  * Otherwise modes 0..3 encode/decode INT4/UINT4, 4..7
  * encode/decode MX E2M3/E3M2, 8/9 encode/decode scaled signed q,
  * and 10/11 encode/decode the AME MXINT4 value q/4.
  * One fire captures one result. Scale is the separate UE8M0 byte.
  */
class SharedFiniteConvert extends Module {
  val io = IO(new Bundle {
    val fire = Input(Bool())
    val e2m1 = Input(Bool())
    val mode = Input(UInt(4.W))
    val src = Input(UInt(32.W))
    val factor = Input(UInt(8.W))
    val result = Output(UInt(32.W))
    val fflags = Output(UInt(5.W))
  })

  val fp6 = io.mode(2)
  val e3 = io.mode(0)
  val unsigned = io.mode === 1.U || io.mode === 3.U
  val scaled = io.e2m1 || fp6 || io.mode(3)
  // Keep the effective exponent signed: codes 0 and 1 are legal. Check
  // the reserved code against the original byte before the Q2 adjustment.
  val scale = Mux(scaled, io.factor, 127.U).zext - Mux(io.mode(3) && io.mode(1), 2.S, 0.S)
  val badScale = scaled && io.factor.andR

  // At the smallest scale a FP32 subnormal has magnitude < 2. After
  // seven leading zeroes it is below 2^-5, half the smallest FP6 step.
  // The kept window covers six shifts plus four payload bits and guard.
  val sign = io.src(31)
  val exp = io.src(30, 23)
  val frac = io.src(22, 0)
  val head = Cat(exp.orR, frac(22, 13))
  val prefix = head(10, 4)
  val shift = Mux(prefix.orR, PriorityEncoder(Reverse(prefix)), 7.U)
  val normalized = (head << shift)(10, 0)
  val relExp = Mux(exp.orR, exp, 1.U).zext -& scale - shift.zext
  val nonzero = io.src(30, 0).orR
  val special = exp.andR
  val nan = special && frac.orR

  // Every target grid needs zero to four retained significand bits.
  // Form the five RNE candidates in parallel with the exponent decode.
  val rounded = (0 to 4).map { n =>
    val keep = if (n == 0) 0.U(1.W) else normalized(10, 11 - n)
    val guard = normalized(10 - n)
    val sticky = normalized(9 - n, 0).orR || frac(12, 0).orR
    (keep +& (guard && (sticky || keep(0))), guard || sticky)
  }
  def quantize(fracBits: Int, bias: Int, maxExp: Int, integer: Boolean): (UInt, Bool, Bool) = {
    val minGrid = if (integer) 0 else 1 - bias - fracBits
    val ranges = (minGrid - 1 to maxExp).map { e =>
      val keep = if (integer) e + 1 else (e - minGrid + 1).min(fracBits + 1)
      val base = if (integer || e < 1 - bias) 0 else (e + bias - 1) << fracBits
      val (mant, lost) = rounded(keep)
      val code = base.U(6.W) + mant
      (relExp === e.S, code, lost)
    }
    val mag = Mux1H(ranges.map { case (sel, code, _) => sel -> code })
    val lost = Mux1H(ranges.map { case (sel, _, nx) => sel -> nx }) || (nonzero && relExp < (minGrid - 1).S)
    (mag, lost, relExp > maxExp.S)
  }
  val (intMag, intLost, largeInt) = quantize(0, 0, 3, integer = true)
  val intLimit = Mux(unsigned, Mux(sign, 0.U, 15.U), Mux(sign, 8.U, 7.U))
  val clipped = badScale || special || largeInt || intMag > intLimit
  val sat = Mux(badScale || !sign || nan, Mux(unsigned, 15.U, 7.U), Mux(unsigned, 0.U, 8.U))
  val intCode = Mux(clipped, sat, Mux(sign, -intMag(3, 0), intMag(3, 0)))
  val intFlags = Cat(clipped, 0.U(3.W), !clipped && intLost)
  val (m2, nx2, big2) = quantize(3, 1, 2, integer = false)
  val (m3, nx3, big3) = quantize(2, 3, 4, integer = false)
  val (m4, nx4, big4) = quantize(1, 1, 2, integer = false)
  val fpMag = Mux(io.e2m1, m4, Mux(e3, m3, m2))
  val invalid = badScale || nan
  val over = special || Mux(io.e2m1, big4 || fpMag(3), Mux(e3, big3, big2) || fpMag(5))
  val lost = Mux(io.e2m1, nx4, Mux(e3, nx3, nx2))
  val fp6Code = Mux(invalid, 31.U, Cat(sign, Mux(over, 31.U, fpMag(4, 0))))
  val fp4Code = Mux(invalid, 7.U, Cat(sign, Mux(over, 7.U, fpMag(2, 0))))
  val fpCode = Mux(io.e2m1, fp4Code, fp6Code)
  val fpFlags = Mux(invalid, 16.U, Cat(0.U(2.W), over,
    !over && lost && fpMag < Mux(io.e2m1, 2.U, Mux(e3, 4.U, 8.U)), over || lost))

  // Decode the small finite alphabets to their exact normalized 4-bit
  // significand and exponent. Scale only changes the FP32 exponent.
  def entry(value: Float): UInt = {
    val bits = java.lang.Float.floatToRawIntBits(value)
    val exponent = if (value == 0) 0 else (bits >>> 23) - 127
    val sig = if (value == 0) 0 else 8 | ((bits >>> 20) & 7)
    (((exponent & 15) << 4) | sig).U(8.W)
  }
  def fpTable(f: Int, bias: Int): UInt = VecInit((0 until 32).map { code =>
    val exp = code >> f
    val frac = code & ((1 << f) - 1)
    entry(Math.scalb((frac + (if (exp == 0) 0 else 1 << f)).toFloat, exp.max(1) - bias - f))
  })(io.src(4, 0))
  val intSign = !unsigned && io.src(3)
  val nibble = io.src(3, 0)
  val intParts = VecInit((0 until 16).map(i => entry(i.toFloat)))(Mux(intSign, -nibble, nibble))
  val fp4Parts = VecInit((0 until 8).map { code =>
    val exponent = code >> 1
    val fraction = code & 1
    entry(Math.scalb((fraction + (if (exponent == 0) 0 else 2)).toFloat, exponent.max(1) - 2))
  })(io.src(2, 0))
  val parts = Mux(io.e2m1, fp4Parts, Mux(fp6, Mux(e3, fpTable(2, 3), fpTable(3, 1)), intParts))
  val sig = parts(3, 0)
  val decSign = Mux(io.e2m1, io.src(3), Mux(fp6, io.src(5), intSign))
  val decExp = scale +& parts(7, 4).asSInt
  val decOver = sig.orR && decExp >= 255.S
  val denorm = Cat(sig, 0.U(5.W)) >> (1.S - decExp).asUInt(2, 0)
  val expansion = Mux(decExp < 1.S, Cat(0.U(8.W), denorm(7, 0), 0.U(15.W)),
    Cat(decExp.asUInt(7, 0), sig(2, 0), 0.U(20.W)))
  val decoded = Mux(badScale, "h7fc00000".U, Cat(decSign,
    Mux(decOver, "h7f800000".U(31.W), Mux(sig.orR, expansion, 0.U))))
  val decodedFlags = Mux(badScale, 16.U, Mux(decOver, 5.U, 0.U))
  val decode = Mux(io.mode(3), io.mode(0), io.mode(1))
  io.result := RegEnable(Mux(decode, decoded, Mux(io.e2m1 || fp6, fpCode, intCode)), io.fire)
  io.fflags := RegEnable(Mux(decode, decodedFlags, Mux(io.e2m1 || fp6, fpFlags, intFlags)), io.fire)
}
