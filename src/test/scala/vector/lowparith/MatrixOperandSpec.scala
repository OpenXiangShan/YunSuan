package yunsuan.vector.lowparith

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import yunsuan.vector.cvt.SharedFiniteConvert

class MatrixOperandSpec extends AnyFlatSpec with ChiselScalatestTester {
  private def bits(x: Float): Long = java.lang.Float.floatToIntBits(x).toLong & 0xffffffffL

  private def fp6(code: Int, frac: Int): Double = {
    val bias = if (frac == 3) 1 else 3
    val exp = (code & 31) >> frac
    val fraction = (code & ((1 << frac) - 1)).toDouble / (1 << frac)
    val abs = Math.scalb(if (exp == 0) fraction else 1.0 + fraction, exp.max(1) - bias)
    if ((code & 32) == 0) abs else -abs
  }

  "SharedFiniteConvert" should "convert matrix operands and round ties at format boundaries" in {
    test(new SharedFiniteConvert).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      d.io.e2m1.poke(false.B)
      def run(mode: Int, input: Long, factor: Int, result: Long, flags: Int): Unit = {
        d.io.mode.poke(mode.U)
        d.io.src.poke(input.U)
        d.io.factor.poke(factor.U)
        d.io.fire.poke(true.B)
        d.clock.step()
        withClue(s"mode=$mode input=${input.toHexString} factor=$factor") {
          d.io.result.expect(result.U)
          d.io.fflags.expect(flags.U)
        }
      }
      for (unsigned <- 0 to 1) {
        val low = if (unsigned == 1) 0 else -8
        val high = if (unsigned == 1) 15 else 7
        for (quarter <- -100 to 100) {
          val x = quarter / 4.0
          val q = Math.rint(x).toInt
          val flags = if (q < low || q > high) 16 else if (q != x) 1 else 0
          run(unsigned, bits(x.toFloat), 255, q.max(low).min(high) & 15, flags)
        }
        for (code <- 0 until 16) {
          val q = if (unsigned == 0 && code >= 8) code - 16 else code
          run(2 + unsigned, 0xaaaa00f0L | code, 0, bits(q.toFloat), 0)
        }
        for (rawNaN <- Seq(0x7f800001L, 0xffc00000L)) run(unsigned, rawNaN, 127, high, 16)
        run(unsigned, bits(Float.NegativeInfinity), 127, low & 15, 16)
        run(unsigned, bits(Float.PositiveInfinity), 127, high, 16)
      }
      for (factor <- Seq(0, 1, 126, 127, 128, 253, 254); code <- 0 until 16) {
        val q = if (code < 8) code else code - 16
        val x = Math.scalb(q.toDouble, factor - 127).toFloat
        run(9, code, factor, bits(x), if (x.isInfinite) 5 else 0)
        if (!x.isInfinite) run(8, bits(x), factor, code, 0)
      }
      run(8, bits(5f), 128, 2, 1)
      run(8, bits(-15f), 128, 8, 1)
      run(8, bits(15f), 128, 7, 16)
      run(8, 0x00000001, 254, 0, 1)
      run(8, bits(-1f), 255, 7, 16)
      run(9, 0, 255, 0x7fc00000L, 16)
      for ((frac, fmt) <- Seq(3, 2).zipWithIndex; code <- 0 until 64) {
        val x = fp6(code, frac)
        for (factor <- Seq(0, 120, 127, 135, 254)) {
          val scaled = Math.scalb(x, factor - 127).toFloat
          run(6 + fmt, 0xffffffc0L | code, factor, bits(scaled), if (scaled.isInfinite) 5 else 0)
          if (!scaled.isInfinite) run(4 + fmt, bits(scaled), factor, code, 0)
        }
        if ((code & 31) < 31) {
          val mid = (x + fp6(code + 1, frac)) * 0.5
          val q = if ((code & 1) == 0) code else code + 1
          run(4 + fmt, bits(mid.toFloat), 127, q, if ((q & 31) < (1 << frac)) 3 else 1)
        }
        run(6 + fmt, code, 255, 0x7fc00000L, 16)
        run(4 + fmt, bits(x.toFloat), 255, 31, 16)
      }
      // At scale 2^-127 the first E3M2 midpoint is FP32 subnormal.
      // The bit immediately below the normalization window breaks the tie.
      for (sign <- Seq(0, 1)) {
        val signBit = sign.toLong << 31
        run(5, signBit | 0x0001ffffL, 0, sign << 5, 3)
        run(5, signBit | 0x00020000L, 0, sign << 5, 3)
        run(5, signBit | 0x00020001L, 0, (sign << 5) | 1, 3)
      }
      for (fmt <- 0 to 1) {
        run(4 + fmt, bits(Float.NaN), 127, 31, 16)
        run(4 + fmt, bits(Float.NegativeInfinity), 127, 63, 5)
        run(4 + fmt, bits(Float.MaxValue), 127, 31, 5)
      }
      d.io.fire.poke(false.B)
      d.io.src.poke(0.U)
      d.io.mode.poke(0.U)
      d.clock.step(3)
      d.io.result.expect(31.U)
      d.io.fflags.expect(5.U)
    }
  }

  "MatrixBlockDot" should "sum masked FP6 bytes and INT4 nibbles using staged MX scales" in {
    test(new MatrixBlockDot(8)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      val random = new scala.util.Random(1735)
      val formats = Seq(BlockDotFormat.mxInt4, BlockDotFormat.mxE2M3, BlockDotFormat.mxE3M2)
      d.io.flush.poke(false.B)
      d.io.cmd.valid.poke(false.B)
      d.io.in.valid.poke(false.B)
      d.io.out.ready.poke(false.B)
      for (fmt <- formats.indices; example <- 0 until 13) {
        val width = if (fmt == 0) 4 else 8
        def unpack(x: Int): Double = if (fmt != 0) fp6(x & 63, if (fmt == 1) 3 else 2)
          else if (x < 8) x.toDouble else x.toDouble - 16
        val a = Seq.fill(32)(if (example == 11) 7 else random.nextInt(1 << width))
        val w = Seq.fill(32)(if (example == 11) 7 else random.nextInt(1 << width))
        val active = Seq.fill(32)(example == 11 || (example != 0 && random.nextBoolean()))
        val sa = if (example == 12) 255 else if (example == 11) 254 else 117 + example
        val sw = if (example == 11) 0 else 137 - example
        val seed = if (example == 11) 0.0f else -0.125f
        d.io.cmd.valid.poke(true.B)
        d.io.cmd.ready.expect(true.B)
        val c = d.io.cmd.bits
        c.format.poke(formats(fmt))
        c.scaleA.poke(sa.U)
        c.scaleW.poke(sw.U)
        c.seed.poke(bits(seed).U)
        d.clock.step()
        d.io.cmd.valid.poke(false.B)
        def pack(v: Seq[Int], bits: Int) = v.reverse.foldLeft(BigInt(0))((acc, x) => (acc << bits) | x)
        for (start <- 0 until 32 by 8) {
          d.io.in.valid.poke(true.B)
          d.io.in.ready.expect(true.B)
          d.io.in.bits.a.poke(pack(a.slice(start, start + 8), width).U)
          d.io.in.bits.w.poke(pack(w.slice(start, start + 8), width).U)
          d.io.in.bits.mask.poke(pack(active.slice(start, start + 8).map(b => if (b) 1 else 0), 1).U)
          d.io.in.bits.last.poke((start == 24).B)
          d.clock.step()
          d.io.in.valid.poke(false.B)
          if (start == 8) d.clock.step(2)
        }
        val sum = a.indices.filter(active).map(i => unpack(a(i)) * unpack(w(i))).sum.toFloat
        val sx = if (sa == 255) Float.NaN else Math.scalb(1.0f, sa - 127)
        val expected = ((sum * sx) * Math.scalb(1.0f, sw - 127)) + seed
        var waited = 0
        while (!d.io.out.valid.peek().litToBoolean && waited < 32) {
          d.clock.step()
          waited += 1
        }
        d.io.out.valid.expect(true.B)
        d.io.out.bits.data.expect(bits(expected).U)
        d.io.out.bits.fflags.expect((if (example == 11) 5 else 0).U)
        d.clock.step(2)
        d.io.out.bits.data.expect(bits(expected).U)
        d.io.out.ready.poke(true.B)
        d.clock.step()
        d.io.out.ready.poke(false.B)
      }
    }
  }

  it should "finish on the accepted last beat and preserve intermediate MX rounding" in {
    test(new MatrixBlockDot(8)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      d.io.flush.poke(false.B)
      d.io.out.ready.poke(false.B)
      d.io.in.valid.poke(false.B)
      def dot(k: Int, a: Int, w: Int, seed: Float, expected: Float, flags: Int): Int = {
        d.io.cmd.ready.expect(true.B)
        d.io.cmd.valid.poke(true.B)
        d.io.cmd.bits.format.poke(BlockDotFormat.mxInt4)
        d.io.cmd.bits.seed.poke(bits(seed).U)
        d.io.cmd.bits.scaleA.poke(a.U)
        d.io.cmd.bits.scaleW.poke(w.U)
        d.clock.step()
        d.io.cmd.valid.poke(false.B)
        d.io.in.bits.a.poke("h11111111".U)
        d.io.in.bits.w.poke("h11111111".U)
        for (offset <- 0 until k by 8) {
          val last = k - offset <= 8
          d.io.in.bits.last.poke(last.B)
          d.io.in.bits.mask.poke(((1 << (k-offset).min(8)) - 1).U)
          if (last) { d.io.in.valid.poke(false.B); d.clock.step() }
          d.io.in.valid.poke(true.B)
          d.io.in.ready.expect(true.B)
          d.clock.step()
        }
        d.io.in.valid.poke(false.B)
        d.io.in.ready.expect(false.B)
        var wait = 0
        while (!d.io.out.valid.peek().litToBoolean && wait < 32) { d.clock.step(); wait += 1 }
        d.io.out.valid.expect(true.B)
        d.clock.step(2)
        d.io.out.bits.data.expect(bits(expected).U)
        d.io.out.bits.fflags.expect(flags.U)
        d.io.out.ready.poke(true.B)
        d.clock.step()
        d.io.out.ready.poke(false.B)
        wait
      }
      val fast = dot(1, 125, 129, 0f, 1f, 0)
      for (k <- Seq(8,9,16,17,31,32)) assert(dot(k, 127, 127, -0.0f, k.toFloat, 0) == fast)
      assert(dot(5, 128, 128, 1f, 21f, 0) == fast + 3)
      assert(dot(32, 254, 0, 0f, Float.PositiveInfinity, 5) > fast)
      dot(1, 0, 254, 0f, 1f, 0)
    }
  }

  it should "discard every in-flight stage on flush before accepting the next block" in {
    test(new MatrixBlockDot(8)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      d.io.cmd.valid.poke(false.B)
      d.io.in.valid.poke(false.B)
      d.io.out.ready.poke(false.B)
      d.io.flush.poke(false.B)
      def start(seed: Long): Unit = {
        d.io.cmd.ready.expect(true.B)
        d.io.cmd.valid.poke(true.B)
        d.io.cmd.bits.format.poke(BlockDotFormat.mxInt4)
        d.io.cmd.bits.seed.poke(seed.U)
        d.io.cmd.bits.scaleA.poke(127.U)
        d.io.cmd.bits.scaleW.poke(127.U)
        d.clock.step()
        d.io.cmd.valid.poke(false.B)
      }
      def send(beats: Int): Unit = {
        d.io.in.valid.poke(true.B)
        d.io.in.bits.a.poke("h11111111".U)
        d.io.in.bits.w.poke("h11111111".U)
        d.io.in.bits.mask.poke("hff".U)
        for (i <- 0 until beats) {
          d.io.in.bits.last.poke((i == 3).B)
          d.io.in.ready.expect(true.B)
          d.clock.step()
        }
        d.io.in.valid.poke(false.B)
      }
      def waitResult(): Int = {
        var cycles = 0
        while (!d.io.out.valid.peek().litToBoolean && cycles < 32) {
          d.clock.step()
          cycles += 1
        }
        d.io.out.valid.expect(true.B)
        cycles
      }
      // Measure the same nonzero-seed path we interrupt and replay. A
      // zero seed now bypasses three stages and would leave them untested.
      start(bits(7.0f))
      send(4)
      val drain = waitResult()
      d.io.out.ready.poke(true.B)
      d.clock.step()
      d.io.out.ready.poke(false.B)
      for (offset <- 0 to 4 + drain) {
        start(bits(-15.0f))
        send(offset.min(4))
        if (offset > 4) d.clock.step(offset - 4)
        d.io.flush.poke(true.B)
        d.clock.step()
        d.io.flush.poke(false.B)
        d.io.out.valid.expect(false.B)
        start(bits(7.0f))
        send(4)
        assert(waitResult() == drain)
        d.io.out.bits.data.expect(bits(39.0f).U)
        d.io.out.bits.fflags.expect(0.U)
        d.io.out.ready.poke(true.B)
        d.clock.step()
        d.io.out.ready.poke(false.B)
      }
    }
  }
}
