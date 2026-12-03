package yunsuan.vector.lowparith

import chisel3._
import chiseltest._
import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Paths}
import org.scalatest.flatspec.AnyFlatSpec
import scala.util.Random

class BF16ArithmeticSpec extends AnyFlatSpec with ChiselScalatestTester {
  case class Expected(bits: Int, flags: Int)
  case class Beat(tag: Int, mask: Int, values: Seq[Expected])

  // A finite BF16 is an integer multiple of 2^-133. Align exactly, perform
  // the operation in integer arithmetic and round the magnitude once.
  private def reference(a: Int, b: Int, mul: Boolean): Expected = {
    def exp(x: Int): Int = (x >> 7) & 255
    def frac(x: Int): Int = x & 127
    def nan(x: Int): Boolean = exp(x) == 255 && frac(x) != 0
    def snan(x: Int): Boolean = nan(x) && (x & 64) == 0
    def inf(x: Int): Boolean = (x & 32767) == 32640
    def zero(x: Int): Boolean = (x & 32767) == 0
    def integer(x: Int): BigInt = {
      val e = exp(x)
      val mag = if (e == 0) BigInt(frac(x)) else BigInt(128 + frac(x)) << (e - 1)
      if (x >= 32768) -mag else mag
    }
    val sign = (a ^ b) & 32768
    val invalid = if (mul) (inf(a) && zero(b)) || (zero(a) && inf(b))
                  else inf(a) && inf(b) && sign != 0
    if (nan(a) || nan(b) || invalid)
      return Expected(0x7fc0, if (snan(a) || snan(b) || invalid) 16 else 0)
    if (inf(a) || inf(b))
      return Expected(if (mul) sign | 0x7f80 else if (inf(a)) a else b, 0)
    val exact = if (mul) integer(a) * integer(b) else integer(a) + integer(b)
    val power = if (mul) -266 else -133
    if (exact == 0)
      return Expected(if (mul) sign else if (a == 32768 && b == 32768) 32768 else 0, 0)
    val mag = exact.abs
    // Tininess before rounding: the exact magnitude is below the smallest
    // normal 2^-126, even if RNE rounds it up to the smallest normal.
    val tiny = mag < (BigInt(1) << (-126 - power))
    val discard = (mag.bitLength - 8).max(-133 - power).max(0)
    val unit = BigInt(1) << discard
    val (retained, rem) = mag /% unit
    val inc = rem * 2 > unit || (rem * 2 == unit && retained.testBit(0))
    val rounded = (retained + (if (inc) 1 else 0)) << discard
    val biased = rounded.bitLength - 1 + power + 127
    val negative = if (exact < 0) 32768 else 0
    val nx = if (rem != 0) 1 else 0
    val uf = if (tiny && nx != 0) 2 else 0
    if (biased >= 255) Expected(negative | 0x7f80, 5)
    else if (biased <= 0 || rounded == 0)
      Expected(negative | (rounded >> (-133 - power)).toInt, uf + nx)
    else Expected(negative | (biased << 7) | ((rounded >> (rounded.bitLength - 8)).toInt & 127), uf + nx)
  }

  it should "return R1 results, accrued active flags and the matching tag after two edges" in {
    test(new BF16Arithmetic(lanes = 2)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val rng = new Random(61125)
      val positive = Seq(0, 1, 2, 0x40, 0x7e, 0x7f, 0x80, 0x81, 0x100,
        0x3b80, 0x3eff, 0x3f00, 0x3f7f, 0x3f80, 0x3f81, 0x4000,
        0x7f7e, 0x7f7f, 0x7f80, 0x7f81, 0x7fc0, 0x7fff)
      val edges = positive ++ positive.map(_ | 0x8000)
      val directed = for (a <- edges; b <- edges; mul <- Seq(false, true)) yield (a, b, mul)
      val random = Seq.fill(4096)((rng.nextInt(65536), rng.nextInt(65536), rng.nextBoolean()))
      var pending = Option.empty[Beat]
      var lanesChecked = 0
      var retired = 0
      var killed = 0
      var bubbles = 0
      var tick = 0
      def drive(a: Int, b: Int, mul: Boolean, valid: Boolean, flush: Boolean, mask: Int): Unit = {
        val operands = Seq((a, b), (rng.nextInt(65536), rng.nextInt(65536)))
        val tag = tick & 255
        dut.io.in.valid.poke(valid.B)
        dut.io.flush.poke(flush.B)
        dut.io.in.bits.tag.poke(tag.U)
        dut.io.in.bits.active.poke(mask.U)
        dut.io.in.bits.mul.poke(mul.B)
        for (((x, y), i) <- operands.zipWithIndex) {
          dut.io.in.bits.a(i).poke(x.U)
          dut.io.in.bits.b(i).poke(y.U)
        }
        if (flush) {
          dut.io.out.valid.expect(false.B)
          if (pending.nonEmpty) killed += 1
          pending = None
        }
        dut.clock.step()
        dut.io.out.valid.expect(pending.nonEmpty.B)
        pending.foreach { beat =>
          dut.io.out.bits.tag.expect(beat.tag.U)
          dut.io.out.bits.active.expect(beat.mask.U)
          val active = beat.values.zipWithIndex.filter { case (_, i) => (beat.mask & (1 << i)) != 0 }
          for ((answer, i) <- active) dut.io.out.bits.result(i).expect(answer.bits.U)
          dut.io.out.bits.flags.expect(active.foldLeft(0)(_ | _._1.flags).U)
          lanesChecked += active.size
          retired += 1
        }
        if (!valid) bubbles += 1
        pending = Option.when(valid && !flush)(Beat(tag, mask, operands.map {
          case (x, y) => reference(x, y, mul)
        }))
        tick += 1
      }
      dut.io.in.valid.poke(false.B)
      dut.io.flush.poke(false.B)
      dut.clock.step(2)
      directed.foreach { case (a, b, mul) => drive(a, b, mul, valid = true, flush = false, mask = 1) }
      random.foreach { case (a, b, mul) =>
        drive(a, b, mul, valid = rng.nextInt(10) != 0, flush = rng.nextInt(31) == 0, mask = rng.nextInt(4))
      }
      drive(0, 0, mul = false, valid = false, flush = false, mask = 0)
      assert(lanesChecked >= directed.size && killed > 0)
      println(s"BF16_ARITH_PASS lanes=$lanesChecked retired=$retired killed=$killed bubbles=$bubbles directed=${directed.size} seed=61125")

      // Optional replay of R1's saved Qwen and numeric-edge fixtures. Each
      // little-endian record contains a,b,result (u16), flags and operation.
      for (directory <- sys.env.get("LOWP_BF16_REPLAY_DIR"); name <- Seq("model.bin", "edge.bin")) {
        val path = Paths.get(directory, name)
        val input = ByteBuffer.wrap(Files.readAllBytes(path)).order(ByteOrder.LITTLE_ENDIAN)
        require(input.remaining > 0 && input.remaining % 8 == 0, s"Malformed BF16 vectors: $path")
        var previous = Option.empty[Expected]
        var count = 0
        def check(): Unit = previous.foreach { answer =>
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.result(0).expect(answer.bits.U)
          dut.io.out.bits.flags.expect(answer.flags.U)
        }
        dut.io.in.bits.active.poke(1.U)
        while (input.hasRemaining) {
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.a(0).poke((input.getShort & 65535).U)
          dut.io.in.bits.b(0).poke((input.getShort & 65535).U)
          val next = Expected(input.getShort & 65535, input.get & 255)
          dut.io.in.bits.mul.poke((input.get != 0).B)
          dut.clock.step()
          check()
          previous = Some(next)
          count += 1
        }
        dut.io.in.valid.poke(false.B)
        dut.clock.step()
        check()
        println(s"BF16_ARITH_REPLAY_PASS file=$name values=$count")
      }
    }
  }

  it should "raise UF and NX when RNE promotes a tiny product to the smallest normal" in {
    // 0x0080 (2^-126) x 0x3f7f (255/256) = 255 * 2^-134, just below 2^-126.
    // RNE rounds it up to the smallest normal 0x0080, but the exact result was
    // tiny, so the flags must be UF | NX = 0x03 rather than NX alone.
    test(new BF16Arithmetic(lanes = 1)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.flush.poke(false.B)
      dut.clock.step(2)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.a(0).poke("h0080".U)
      dut.io.in.bits.b(0).poke("h3f7f".U)
      dut.io.in.bits.mul.poke(true.B)
      dut.io.in.bits.active.poke(1.U)
      dut.io.in.bits.tag.poke(0.U)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.result(0).expect("h0080".U)
      dut.io.out.bits.flags.expect(3.U)
    }
  }
}
