package yunsuan.vector.VectorConvert

import chisel3._
import chisel3.util._
import yunsuan.util.GatedValidRegNext
import yunsuan.vector.VectorConvert.RoundingModle._
import yunsuan.vector.VectorConvert.util.{CLZ, RoundingUnit}

class FP32ToMXFPFormat(
  expWidth: Int,
  fracWidth: Int,
  bias: Int,
  maxFiniteFrac: Int,
  hasNaN: Boolean,
  hasInfinity: Boolean = false,
  pipeline: Boolean = false
) extends Module {
  require(!hasInfinity || hasNaN)
  private val formatWidth = 1 + expWidth + fracWidth
  private val maxExpField = (1 << expWidth) - 1
  private val maxFiniteExp = if (hasInfinity) maxExpField - 1 else maxExpField
  private val minNormalExp = 1 - bias

  val io = IO(new Bundle {
    val fire = if (pipeline) Some(Input(Bool())) else None
    val src = Input(UInt(32.W))
    val factor = Input(UInt(8.W))
    val rm = Input(UInt(3.W))
    val result = Output(UInt(formatWidth.W))
    val fflags = Output(UInt(5.W))
  })

  val signNext = io.src(31)
  val exp = io.src(30, 23)
  val frac = io.src(22, 0)
  val expIsZero = !exp.orR
  val expIsOnes = exp.andR
  val fracNotZero = frac.orR
  val isZeroNext = expIsZero && !fracNotZero
  val isInfNext = expIsOnes && !fracNotZero
  val isNaNNext = expIsOnes && fracNotZero
  val isSNaNNext = isNaNNext && !frac(22)
  val factorIsNaNNext = io.factor.andR

  val subnormalLzc = CLZ(frac)
  val normalizedSubnormal = (Cat(0.U(1.W), frac) << (subnormalLzc + 1.U))(23, 0)
  val normalizedSigNext = Mux(expIsZero, normalizedSubnormal, Cat(1.U(1.W), frac))
  // FP32 and UE8M0 have the same bias. In biased units a subnormal's
  // exponent is -LZC(frac); [-23 - 255, 255] fits in ten signed bits.
  val scaledExpNext = Mux(expIsZero, -subnormalLzc.zext, exp.zext) -& io.factor.zext

  // Optional real arithmetic boundary: prepared value and matching controls.
  def stage[T <: Data](value: T): T = if (pipeline) RegEnable(value, io.fire.get) else value
  val sign = stage(signNext)
  val normalizedSig = stage(normalizedSigNext)
  val scaledExp = stage(scaledExpNext)
  val isZero = stage(isZeroNext)
  val isInf = stage(isInfNext)
  val isNaN = stage(isNaNNext)
  val isSNaN = stage(isSNaNNext)
  val factorIsNaN = stage(factorIsNaNNext)
  val stageRm = stage(io.rm)

  val useNormal = scaledExp >= minNormalExp.S(12.W)

  val normalRounder = Module(new RoundingUnit(fracWidth + 1))
  normalRounder.io.in := normalizedSig(23, 23 - fracWidth)
  normalRounder.io.roundIn := normalizedSig(22 - fracWidth)
  normalRounder.io.stickyIn := normalizedSig(21 - fracWidth, 0).orR
  normalRounder.io.signIn := sign
  normalRounder.io.rm := stageRm
  val normalRounded = normalRounder.io.in +& normalRounder.io.r_up.asUInt
  val normalCarry = normalRounded(fracWidth + 1)
  val normalFrac = normalRounded(fracWidth - 1, 0)
  val normalExp = Wire(SInt(12.W))
  normalExp := scaledExp + bias.S(12.W) + normalCarry.asUInt.zext
  val normalOverflows = normalExp > maxFiniteExp.S(12.W) ||
    (normalExp === maxFiniteExp.S(12.W) && normalFrac > maxFiniteFrac.U)
  val normalPayload = sign ## normalExp.asUInt(expWidth - 1, 0) ## normalFrac

  // Only fracWidth+1 exponent distances can put a nonzero bit in the
  // retained fraction or round bit. Deeper underflow still contributes
  // sticky for directed rounding and NX. Build each window in parallel.
  val subWindows = (1 to fracWidth + 1).map { distance =>
    val roundBit = 22 - fracWidth + distance
    val kept = normalizedSig(23, roundBit).pad(fracWidth + 1)
    val sticky = normalizedSig(roundBit - 1, 0).orR
    (scaledExp === (minNormalExp - distance).S) -> Cat(kept, sticky)
  }
  val tiny = scaledExp < (minNormalExp - fracWidth - 1).S
  val subBits = Mux1H(subWindows :+ (tiny -> Cat(0.U((fracWidth + 1).W), normalizedSig.orR)))
  val subRounder = Module(new RoundingUnit(fracWidth))
  subRounder.io.in := subBits(fracWidth + 1, 2)
  subRounder.io.roundIn := subBits(1)
  subRounder.io.stickyIn := subBits(0)
  subRounder.io.signIn := sign
  subRounder.io.rm := stageRm
  val subRounded = subRounder.io.in +& subRounder.io.r_up.asUInt
  val subRoundsToNormal = subRounded(fracWidth)
  val subPayload = sign ## Mux(subRoundsToNormal, 1.U(expWidth.W), 0.U(expWidth.W)) ##
    Mux(subRoundsToNormal, 0.U(fracWidth.W), subRounded(fracWidth - 1, 0))

  val maxFinitePayload = sign ## maxFiniteExp.U(expWidth.W) ## maxFiniteFrac.U(fracWidth.W)
  val positiveMaxFinite = 0.U(1.W) ## maxFiniteExp.U(expWidth.W) ## maxFiniteFrac.U(fracWidth.W)
  val nanFraction = if (hasInfinity) 1 << (fracWidth - 1) else (1 << fracWidth) - 1
  val nanPayload = if (hasNaN) 0.U(1.W) ## maxExpField.U(expWidth.W) ## nanFraction.U(fracWidth.W) else positiveMaxFinite
  val infinityPayload = sign ## maxExpField.U(expWidth.W) ## 0.U(fracWidth.W)
  val toInfinity = stageRm === RNE || stageRm === RMM ||
    (stageRm === RUP && !sign) || (stageRm === RDN && sign)
  val overflowPayload = if (hasInfinity) Mux(toInfinity, infinityPayload, maxFinitePayload) else maxFinitePayload
  val infinityResult = if (hasInfinity) infinityPayload else maxFinitePayload
  val nanLike = isNaN || factorIsNaN
  val finiteOverflow = !nanLike && !isInf && !isZero && useNormal && normalOverflows
  val overflow = finiteOverflow || (!nanLike && isInf && !hasInfinity.B)
  val underflow = !nanLike && !isInf && !isZero && !useNormal && subRounder.io.inexact && !subRoundsToNormal
  val inexact = overflow || (!nanLike && !isInf && !isZero && Mux(useNormal, normalRounder.io.inexact, subRounder.io.inexact))
  val invalid = if (hasNaN) isSNaN else nanLike

  io.result := Mux(nanLike, nanPayload,
    Mux(isInf, infinityResult,
      Mux(finiteOverflow, overflowPayload,
        Mux(isZero, sign ## 0.U((formatWidth - 1).W), Mux(useNormal, normalPayload, subPayload)))))
  io.fflags := Cat(invalid, false.B, overflow, underflow, inexact)
}

class CVT_mxfp extends Module {
  val io = IO(new Bundle {
    val fire = Input(Bool())
    val src = Input(UInt(32.W))
    val factor = Input(UInt(8.W))
    val rm = Input(UInt(3.W))
    val isFp4 = Input(Bool())
    val result = Output(UInt(8.W))
    val fflags = Output(UInt(5.W))
  })
  val e4m3 = Module(new FP32ToMXFPFormat(4, 3, 7, 6, hasNaN = true, pipeline = true))
  val e2m1 = Module(new FP32ToMXFPFormat(2, 1, 1, 1, hasNaN = false, pipeline = true))
  for (converter <- Seq(e4m3, e2m1)) {
    converter.io.fire.get := io.fire
    converter.io.src := io.src
    converter.io.factor := io.factor
    converter.io.rm := io.rm
  }
  val isFp4 = RegEnable(io.isFp4, io.fire)
  val resultNext = Mux(isFp4, Cat(0.U(4.W), e2m1.io.result), e4m3.io.result)
  val fflagsNext = Mux(isFp4, e2m1.io.fflags, e4m3.io.fflags)
  val fireReg = GatedValidRegNext(io.fire)
  io.result := RegEnable(resultNext, 0.U(8.W), fireReg)
  io.fflags := RegEnable(fflagsNext, 0.U(5.W), fireReg)
}
