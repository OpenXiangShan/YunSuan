package yunsuan.vector.cvt

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

class SharedFiniteConvertSpec extends AnyFlatSpec with ChiselScalatestTester {
  "The shared lane" should "switch between matrix and E2M1 at full rate with independent scales and flags" in {
    test(new SharedFiniteConvert).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      def check(fp4: Boolean, mode: Int, src: Long, scale: Int, result: Long, flags: Int): Unit = {
        d.io.fire.poke(true.B)
        d.io.e2m1.poke(fp4.B)
        d.io.mode.poke(mode.U)
        d.io.src.poke(src.U)
        d.io.factor.poke(scale.U)
        d.clock.step()
        d.io.result.expect(result.U)
        d.io.fflags.expect(flags.U)
      }
      val magnitudes = Seq(0.0, 0.5, 1.0, 1.5, 2.0, 3.0, 4.0, 6.0)
      def raw(x: Float): Long = java.lang.Float.floatToRawIntBits(x).toLong & 0xffffffffL
      for (scale <- Seq(0, 1, 127, 254); code <- 0 until 16) {
        val magnitude = magnitudes(code & 7)
        val value = Math.scalb(if (code < 8) magnitude else -magnitude, scale - 127).toFloat
        check(true, 2, code, scale, raw(value), if (value.isInfinite) 5 else 0)
        // The same nibble denotes a signed integer on the following edge.
        check(false, 2, code, scale, raw((if (code < 8) code else code - 16).toFloat), 0)
      }
      check(true, 0, raw(7f), 127, 7, 5)
      check(false, 0, raw(7f), 127, 7, 0)
      check(true, 0, raw(-0.25f), 127, 8, 3)
      check(true, 0, raw(1f), 255, 7, 16)
      check(false, 4, raw(1f), 255, 31, 16)
      d.io.fire.poke(false.B)
      d.io.e2m1.poke(true.B)
      d.clock.step()
      d.io.result.expect(31.U)
      d.io.fflags.expect(16.U)
    }
  }
}
