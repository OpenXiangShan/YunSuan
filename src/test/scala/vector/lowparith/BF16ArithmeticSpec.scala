package yunsuan.vector.lowparith

import chisel3._
import chiseltest._
import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Paths}
import org.scalatest.flatspec.AnyFlatSpec
import scala.util.Random
import yunsuan.vector.cvt.BF16Reference

class BF16ArithmeticSpec extends AnyFlatSpec with ChiselScalatestTester {
  case class Expected(bits: Int, flags: Int)
  case class Beat(tag: Int, mask: Int, values: Seq[Expected])

  private def reference(a: Int, b: Int, mul: Boolean): Expected = {
    val result = if (mul) BF16Reference.mulBF16(a, b, 0) else BF16Reference.addBF16(a, b, 0)
    Expected(result.bits.toInt, result.flags)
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

  it should "test tininess with an unbounded exponent at BF16 precision" in {
    // Ordered by exact positive product. Several entries store 0x0080 but
    // only those below the unbounded-RNE midpoint raise UF.
    val anchors = Seq(
      (0x007f, 0x3f80, 0x007f, 0),
      (0x00fd, 0x3f01, 0x007f, 3),
      (0x0080, 0x3f7f, 0x0080, 3),
      (0x00c5, 0x3f26, 0x0080, 3),
      (0x0092, 0x3f60, 0x0080, 1),
      (0x00d3, 0x3f1b, 0x0080, 1),
      (0x0080, 0x3f80, 0x0080, 0))
    test(new BF16Arithmetic(lanes = 1)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.flush.poke(false.B)
      dut.io.in.bits.active.poke(1.U)
      dut.io.in.bits.tag.poke(0.U)
      dut.io.in.bits.mul.poke(true.B)
      for ((a, b, result, flags) <- anchors; signA <- Seq(0, 0x8000); signB <- Seq(0, 0x8000)) {
        val expected = result | (signA ^ signB)
        assert(reference(a | signA, b | signB, mul = true) == Expected(expected, flags))
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.a(0).poke((a | signA).U)
        dut.io.in.bits.b(0).poke((b | signB).U)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.clock.step()
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.result(0).expect(expected.U)
        dut.io.out.bits.flags.expect(flags.U)
      }
    }
  }
}
