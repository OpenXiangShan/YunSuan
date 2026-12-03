package yunsuan.vector.cvt

import chisel3._
import chisel3.util._
import yunsuan.vector.VectorConvert.{FP32ToInt8, FP32ToMXFPFormat}

/** One optional conversion lane for CUTE-compatible matrix operands.
  * Modes 0/1 encode signed/unsigned INT4, 2/3 decode them. Modes 4/5
  * encode E2M3/E3M2, 6/7 decode them. FP6 uses a separate UE8M0 scale.
  * Modes 8/9 encode/decode signed MXINT4 with a separate UE8M0 scale.
  * All modes use RNE. A fired input updates the result on the next edge.
  */
class MatrixOperandConvert extends Module {
  val io = IO(new Bundle {
    val fire = Input(Bool())
    val mode = Input(UInt(4.W))
    val src = Input(UInt(32.W))
    val factor = Input(UInt(8.W))
    val result = Output(UInt(32.W))
    val fflags = Output(UInt(5.W))
  })

  val scaledInt = io.mode(3)
  val unsigned = !scaledInt && io.mode(0)
  val intEncode = Module(new FP32ToInt8(signed = true, scaled = true))
  intEncode.io.factor.get := Mux(scaledInt, io.factor, 127.U)
  intEncode.io.src := io.src
  intEncode.io.rm := 0.U
  // Signed INT8 contains the entire target range of both INT4 and UINT4.
  val rounded = intEncode.io.result.asSInt
  val below = rounded < Mux(unsigned, 0.S, (-8).S)
  val above = rounded > Mux(unsigned, 15.S, 7.S)
  val invalid = intEncode.io.fflags(4) || below || above
  val nan = io.src(30, 23).andR && io.src(22, 0).orR
  val low = Mux(unsigned, 0.U(4.W), 8.U(4.W))
  val high = Mux(unsigned, 15.U(4.W), 7.U(4.W))
  val intCode = Mux(invalid, Mux(io.src(31) && !nan, low, high), rounded.asUInt(3, 0))
  val intFlags = Mux(invalid, "b10000".U, intEncode.io.fflags)
  val intDecode = Module(new IntegerToFP32(4))
  intDecode.io.src := io.src(3, 0)
  intDecode.io.signed := !unsigned

  // The smallest nonzero scaled integer is 2^-127. Only exponent zero
  // requires a subnormal encoding, and shifting one place is exact.
  val raw = intDecode.io.result
  val exponent = raw(30, 23).zext +& io.factor.zext - 127.S
  val overflow = io.src(3, 0).orR && exponent >= 255.S
  val scaledMagnitude = Mux(exponent === 0.S, Cat(0.U(8.W), 1.U(1.W), raw(22, 1)),
    Cat(exponent.asUInt(7, 0), raw(22, 0)))
  val invalidScale = io.factor.andR
  val scaledDecoded = MuxCase(Cat(raw(31), scaledMagnitude), Seq(
    invalidScale -> "h7fc00000".U, !io.src(3, 0).orR -> 0.U,
    overflow -> Cat(raw(31), "h7f800000".U(31.W))))

  // The PE stores each finite FP6 code right-aligned in a byte. Both
  // formats share the same encode/decode primitives as the original MX FUs.
  val floats = Seq((2, 3, 1), (3, 2, 3)).map { case (exp, frac, bias) =>
    val encode = Module(new FP32ToMXFPFormat(exp, frac, bias, (1 << frac) - 1, hasNaN = false))
    val decode = Module(new FloatToFP32(exp, frac, bias, hasNaN = false))
    encode.io.src := io.src
    decode.io.src := io.src(5, 0)
    encode.io.factor := io.factor
    decode.io.factor := io.factor
    encode.io.rm := 0.U
    decode.io.rm := 0.U
    (encode.io, decode.io)
  }
  val results = Seq(intCode, intCode, intDecode.io.result, intDecode.io.result) ++
    floats.map(_._1.result) ++ floats.map(_._2.result) ++
    Seq(Mux(invalidScale, 7.U, intCode), scaledDecoded)
  val flags = Seq(intFlags, intFlags, 0.U(5.W), 0.U(5.W)) ++
    floats.map(_._1.fflags) ++ floats.map(_._2.fflags) ++
    Seq(Mux(invalidScale, 16.U, intFlags), Mux(invalidScale, 16.U, Mux(overflow, 5.U, 0.U)))
  io.result := RegEnable(VecInit(results.map(_.pad(32)))(io.mode), io.fire)
  io.fflags := RegEnable(VecInit(flags)(io.mode), io.fire)
}
