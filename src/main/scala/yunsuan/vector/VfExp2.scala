package yunsuan.vector

import chisel3._
import chisel3.util._
import yunsuan.VfexpType
import yunsuan.util._
import yunsuan.vector.VectorConvert.RoundingModle._

case class VfExp2Format(
    expWidth: Int,
    fracWidth: Int,
    bias: Int,
    tFracBits: Int,
    coeffFracBits: Int,
    coeffs: Seq[(Int, Int, Int)]
) {
  def width: Int = 1 + expWidth + fracWidth
  def maxExpField: BigInt = (BigInt(1) << expWidth) - 2
  def inf: BigInt = ((BigInt(1) << expWidth) - 1) << fracWidth
  def maxFinite: BigInt =
    (maxExpField << fracWidth) | ((BigInt(1) << fracWidth) - 1)
  def canonicalNaN: BigInt = inf | (BigInt(1) << (fracWidth - 1))
  def sigFracBits: Int = coeffFracBits + 2 * tFracBits
  def segmentBits: Int = log2Ceil(coeffs.length)
}

object VfExp2Tables {
  val fp16 = VfExp2Format(
    expWidth = 5,
    fracWidth = 10,
    bias = 15,
    tFracBits = 17,
    coeffFracBits = 20,
    coeffs = Seq(
      (252950, 726809, 1048576),
      (253926, 730761, 1054270),
      (254980, 734730, 1059994),
      (256412, 738718, 1065750),
      (257726, 742731, 1071537),
      (259293, 746764, 1077355),
      (260584, 750818, 1083205),
      (262669, 754890, 1089087),
      (263402, 758994, 1095000),
      (265682, 763108, 1100946),
      (266896, 767255, 1106924),
      (268249, 771422, 1112935),
      (269856, 775609, 1118978),
      (270942, 779826, 1125054),
      (272731, 784057, 1131163),
      (274108, 788315, 1137305),
      (275254, 792597, 1143480),
      (276908, 796903, 1149689),
      (278100, 801228, 1155932),
      (279529, 805580, 1162209),
      (281304, 809954, 1168519),
      (283099, 814350, 1174864),
      (284983, 818766, 1181244),
      (285690, 823219, 1187658),
      (288096, 827682, 1194106),
      (289646, 832176, 1200590),
      (290339, 836702, 1207109),
      (291996, 841244, 1213664),
      (293601, 845812, 1220254),
      (296120, 850396, 1226880),
      (296819, 855026, 1233542),
      (298510, 859667, 1240240),
      (300888, 864326, 1246974),
      (302509, 869019, 1253745),
      (303538, 873746, 1260553),
      (304834, 878491, 1267397),
      (307404, 883253, 1274279),
      (308248, 888055, 1281198),
      (310203, 892879, 1288155),
      (311596, 897726, 1295150),
      (313215, 902601, 1302182),
      (314924, 907502, 1309253),
      (316670, 912429, 1316362),
      (318433, 917383, 1323510),
      (320550, 922365, 1330696),
      (321870, 927373, 1337922),
      (323636, 932409, 1345187),
      (325744, 937471, 1352491),
      (327100, 942563, 1359835),
      (328840, 947681, 1367219),
      (330701, 952826, 1374642),
      (332423, 958001, 1382107),
      (334962, 963200, 1389611),
      (336053, 968433, 1397157),
      (338326, 973692, 1404743),
      (340673, 978970, 1412371),
      (341642, 984293, 1420040),
      (344340, 989631, 1427751),
      (345351, 995011, 1435503),
      (347160, 1000415, 1443298),
      (349023, 1005847, 1451135),
      (350939, 1011309, 1459014),
      (353892, 1016791, 1466937),
      (355748, 1022313, 1474902),
      (356749, 1027871, 1482910),
      (359515, 1033447, 1490962),
      (360727, 1039068, 1499058),
      (362578, 1044706, 1507198),
      (364836, 1050381, 1515382),
      (367230, 1056081, 1523610),
      (368444, 1061818, 1531883),
      (370456, 1067583, 1540201),
      (372502, 1073380, 1548564),
      (375841, 1079196, 1556973),
      (376701, 1085066, 1565427),
      (379767, 1090950, 1573927),
      (380714, 1096883, 1582474),
      (382795, 1102839, 1591066),
      (384788, 1108828, 1599706),
      (387315, 1114849, 1608392),
      (389808, 1120899, 1617125),
      (392156, 1126981, 1625906),
      (393258, 1133108, 1634735),
      (395339, 1139261, 1643611),
      (397555, 1145446, 1652536),
      (399642, 1151667, 1661509),
      (401887, 1157919, 1670531),
      (404018, 1164208, 1679601),
      (406254, 1170528, 1688722),
      (409472, 1176877, 1697891),
      (410593, 1183276, 1707110),
      (412826, 1189701, 1716380),
      (416312, 1196150, 1725700),
      (418211, 1202651, 1735070),
      (420790, 1209176, 1744491),
      (423106, 1215742, 1753964),
      (424270, 1222351, 1763488),
      (427901, 1228977, 1773063),
      (428797, 1235663, 1782691),
      (431131, 1242373, 1792371),
      (433866, 1249120, 1802103),
      (437235, 1255889, 1811888),
      (438159, 1262721, 1821727),
      (440612, 1269577, 1831618),
      (443011, 1276470, 1841564),
      (445900, 1283405, 1851563),
      (449388, 1290356, 1861617),
      (450194, 1297378, 1871726),
      (452657, 1304422, 1881889),
      (455145, 1311505, 1892107),
      (458950, 1318615, 1902381),
      (460053, 1325787, 1912711),
      (462621, 1332984, 1923097),
      (465107, 1340223, 1933539),
      (467296, 1347507, 1944038),
      (470130, 1354817, 1954594),
      (472668, 1362174, 1965207),
      (475262, 1369571, 1975878),
      (479458, 1376992, 1986607),
      (481464, 1384481, 1997394),
      (483083, 1392001, 2008240),
      (485649, 1399560, 2019144),
      (488276, 1407160, 2030108),
      (492271, 1414790, 2041131),
      (493665, 1422482, 2052214),
      (497718, 1430195, 2063358),
      (498990, 1437972, 2074562),
      (503247, 1445767, 2085826)
    )
  )

  val bf16 = VfExp2Format(
    expWidth = 8,
    fracWidth = 7,
    bias = 127,
    tFracBits = 12,
    coeffFracBits = 16,
    coeffs = Seq(
      (16088, 45417, 65536),
      (16800, 47428, 68438),
      (17544, 49528, 71468),
      (18321, 51721, 74632),
      (19132, 54011, 77936),
      (19979, 56402, 81386),
      (20864, 58899, 84990),
      (21787, 61507, 88753),
      (22752, 64230, 92682),
      (23759, 67074, 96785),
      (24811, 70043, 101070),
      (25910, 73144, 105545),
      (27057, 76383, 110218),
      (28255, 79765, 115098),
      (29506, 83296, 120194),
      (30812, 86984, 125515)
    )
  )

  val fp32 = VfExp2Format(
    expWidth = 8,
    fracWidth = 23,
    bias = 127,
    tFracBits = 24,
    coeffFracBits = 24,
    coeffs = Seq(
      (4047204, 11628951, 16777216),
      (4062809, 11692177, 16868315),
      (4079680, 11755674, 16959908),
      (4102585, 11819495, 17051999),
      (4123608, 11883694, 17144589),
      (4148689, 11948223, 17237683),
      (4169347, 12013085, 17331282),
      (4202709, 12078237, 17425389),
      (4214439, 12143904, 17520007),
      (4250909, 12209723, 17615139),
      (4270344, 12276077, 17710787),
      (4291982, 12342758, 17806955),
      (4317697, 12409741, 17903645),
      (4335079, 12477208, 18000860),
      (4363696, 12544918, 18098603),
      (4385726, 12613047, 18196877),
      (4404063, 12681558, 18295684),
      (4430535, 12750450, 18395027),
      (4449597, 12819643, 18494911),
      (4472467, 12889272, 18595336),
      (4500867, 12959263, 18696307),
      (4529585, 13029593, 18797826),
      (4559735, 13100256, 18899897),
      (4571043, 13171500, 19002521),
      (4609537, 13242907, 19105703),
      (4634340, 13314820, 19209445),
      (4645418, 13387234, 19313750),
      (4671944, 13459907, 19418622),
      (4697618, 13532989, 19524063),
      (4737925, 13606342, 19630078),
      (4749109, 13680421, 19736666),
      (4776157, 13754666, 19843835),
      (4814208, 13829212, 19951585),
      (4840142, 13904306, 20059920),
      (4856607, 13979941, 20168843),
      (4877342, 14055851, 20278358),
      (4918459, 14132049, 20388468),
      (4931967, 14208885, 20499175),
      (4963254, 14286058, 20610483),
      (4985539, 14363612, 20722396),
      (5011442, 14441621, 20834917),
      (5038784, 14520036, 20948048),
      (5066727, 14598870, 21061794),
      (5094927, 14678131, 21176158),
      (5128801, 14757841, 21291142),
      (5149921, 14837972, 21406751),
      (5178170, 14918537, 21522988),
      (5211897, 14999535, 21639855),
      (5233595, 15081003, 21757357),
      (5261447, 15162901, 21875498),
      (5291211, 15245215, 21994280),
      (5318771, 15328012, 22113706),
      (5359392, 15411207, 22233781),
      (5376855, 15494921, 22354509),
      (5413219, 15579065, 22475891),
      (5450772, 15663527, 22597934),
      (5466271, 15748682, 22720638),
      (5509437, 15834103, 22844009),
      (5525617, 15920177, 22968050),
      (5554562, 16006638, 23092764),
      (5584373, 16093558, 23218155),
      (5615020, 16180938, 23344227),
      (5662269, 16268660, 23470985),
      (5691969, 16357015, 23598430),
      (5707980, 16445940, 23726567),
      (5752240, 16535156, 23855400),
      (5771625, 16625093, 23984932),
      (5801245, 16715303, 24115168),
      (5837368, 16806089, 24246111),
      (5875684, 16897300, 24377765),
      (5895111, 16989086, 24510133),
      (5927302, 17081332, 24643221),
      (5960024, 17174074, 24777031),
      (6013453, 17267129, 24911569),
      (6027222, 17361058, 25046836),
      (6076274, 17455197, 25182838),
      (6091424, 17550124, 25319578),
      (6124719, 17645416, 25457061),
      (6156616, 17741249, 25595290),
      (6197043, 17837586, 25734270),
      (6236930, 17934381, 25874004),
      (6274498, 18031690, 26014498),
      (6292133, 18129722, 26155754),
      (6325425, 18228176, 26297777),
      (6360881, 18327138, 26440571),
      (6394267, 18426669, 26584141),
      (6430198, 18526707, 26728490),
      (6464293, 18627332, 26873623),
      (6500056, 18728451, 27019544),
      (6551551, 18830034, 27166258),
      (6569486, 18932411, 27313768),
      (6605223, 19035211, 27462079),
      (6660998, 19138405, 27611196),
      (6691377, 19242412, 27761121),
      (6732640, 19346820, 27911862),
      (6769693, 19451865, 28063421),
      (6788319, 19557624, 28215802),
      (6846411, 19663635, 28369011),
      (6860750, 19770614, 28523052),
      (6898096, 19877965, 28677929),
      (6941859, 19985922, 28833647),
      (6995754, 20094222, 28990212),
      (7010538, 20203541, 29147625),
      (7049791, 20313227, 29305894),
      (7088172, 20423525, 29465022),
      (7134395, 20534488, 29625014),
      (7190208, 20645690, 29785876),
      (7203108, 20758050, 29947609),
      (7242516, 20870753, 30110222),
      (7282316, 20984073, 30273718),
      (7343200, 21097839, 30438101),
      (7360855, 21212585, 30603377),
      (7401943, 21327751, 30769550),
      (7441713, 21443565, 30936626),
      (7476731, 21560108, 31104608),
      (7522077, 21677080, 31273503),
      (7562687, 21794788, 31443315),
      (7604195, 21913135, 31614049),
      (7671323, 22031874, 31785711),
      (7703424, 22151701, 31958304),
      (7729330, 22272016, 32131834),
      (7770385, 22392964, 32306307),
      (7812421, 22514559, 32481727),
      (7876339, 22636645, 32658100),
      (7898645, 22759709, 32835430),
      (7963482, 22883120, 33013723),
      (7983832, 23007558, 33192984),
      (8051957, 23132274, 33373219)
    )
  )
}

// Elaboration only. Fit each line against the *truncated* original Horner
// polynomial, not against real-valued exp2. No coefficients are hand tuned.
private object VfExp2NarrowLines {
  val xBits = 8
  val slopeBits = 9
  val scaleBits = 14
  // BF16 uses a Q11 intercept and five coordinate bits. Shifting both its
  // intercept and coordinate by three lets it use the FP16 Q14 datapath.
  val bfShift = 3
  case class Line(base: Int, slope: Int)

  def fit(fmt: VfExp2Format, shift: Int): Seq[Line] = {
    val xWidth = xBits - shift
    val length = 1 << xWidth
    val localBits = fmt.tFracBits - fmt.segmentBits
    val one = 1L << (fmt.fracWidth + 1) // unit in significand + guard encoding
    val scale = 1L << (scaleBits - shift)
    val cut = fmt.coeffFracBits + fmt.tFracBits - 1 - (fmt.fracWidth + 1)
    require(localBits >= xWidth && cut > 0 && fmt.width == 16)
    fmt.coeffs.zipWithIndex.flatMap { case ((a, b, c), segment) =>
      (0 until (1 << (localBits - xWidth))).map { part =>
        val prefix = Array.tabulate(length) { x =>
          val t = part * length + x
          val h = (((a.toLong * t) >> fmt.tFracBits) + b) >> 1
          val raw = (c.toLong << (fmt.tFracBits - 1)) + h * t
          require(((raw & ((1L << cut) - 1)) != 0) == (segment != 0 || t != 0),
            s"sticky mismatch: segment $segment, coordinate $t")
          (raw >> cut) - one // the leading one is implicit in the table
        }
        // At each x, floor((base + slope*x)/scale) must equal prefix(x).
        // Intersect the inclusive bounds on base. The endpoints alone also
        // bound the candidate slopes; intermediate x's decide exactness.
        val span = (prefix.last - prefix.head) * scale
        val first = math.max(0L, (span - (scale - 1)) / (length - 1)).toInt
        val last = math.min((1L << slopeBits) - 1, (span + scale - 1) / (length - 1)).toInt
        (first to last).iterator.map { m =>
          var lo = 0L
          var hi = one * scale - 1
          var x = 0
          while (x < length && lo <= hi) {
            val bound = prefix(x) * scale - m * x
            lo = math.max(lo, bound)
            hi = math.min(hi, bound + scale - 1)
            x += 1
          }
          (m, lo, hi)
        }.collectFirst { case (m, lo, hi) if lo <= hi => Line((lo << shift).toInt, m) }
          .getOrElse(throw new IllegalArgumentException(s"No exact line: segment $segment, part $part"))
      }
    }
  }
}

object VfExp2Pipe {
  val latency = 6
}

class VfExp2Pipe(fmtFP16: VfExp2Format, fmtBF16Opt: Option[VfExp2Format], laneCount: Int) extends Module {
  import VfExp2Pipe._

  private val hasBF16 = fmtBF16Opt.isDefined
  private val fmtBF16 = fmtBF16Opt.getOrElse(fmtFP16)

  val io = IO(new Bundle {
    val fire = Input(Bool())
    val src = Input(Vec(laneCount, UInt(fmtFP16.width.W)))
    val rm = Input(UInt(3.W))
    val isBF16 = if (hasBF16) Input(Bool()) else Input(Bool())
    val result = Output(Vec(laneCount, UInt(fmtFP16.width.W)))
    val fflags = Output(Vec(laneCount, UInt(5.W)))
  })

  private val kWidth = 9
  private val coeffWidth = fmtFP16.coeffFracBits + 2
  private val tFracBits = fmtFP16.tFracBits
  private val formats = Seq(fmtFP16) ++ fmtBF16Opt.toSeq
  private val productHiWidth = formats.map(f => f.coeffFracBits + 2 - f.segmentBits).max
  private val roundFracBits = fmtFP16.fracWidth + 2 // fraction, guard, sticky
  private val sigScaledWidth = 1 + roundFracBits

  // The polynomial is monotone within each segment. Check its endpoints at
  // elaboration before relying on the unrounded significand being in [1, 2).
  for (fmt <- formats) {
    val t = fmt.tFracBits
    require(t > fmt.segmentBits && t > 1 && fmt.coeffFracBits > fmt.fracWidth)
    val lastT = (BigInt(1) << (t - fmt.segmentBits)) - 1
    val one = BigInt(1) << (fmt.coeffFracBits + t - 1)
    require(fmt.coeffs.forall { case (a, b, c) =>
      val h = (((BigInt(a) * lastT) >> t) + b) >> 1
      val base = BigInt(c) << (t - 1)
      a >= 0 && b >= 0 && base >= one && base + h * lastT < 2 * one
    }, "VfExp2 coefficients require pre-round normalization")
  }

  private val specialKindWidth = 3
  private def spNone = 0.U(specialKindWidth.W)
  private def spSNaN = 1.U(specialKindWidth.W)
  private def spQNaN = 2.U(specialKindWidth.W)
  private def spSubnormal = 3.U(specialKindWidth.W)
  private def spPosInf = 4.U(specialKindWidth.W)
  private def spNegInf = 5.U(specialKindWidth.W)

  private def extendUInt(x: UInt, targetWidth: Int): UInt =
    if (x.getWidth >= targetWidth) x(targetWidth - 1, 0)
    else Cat(0.U((targetWidth - x.getWidth).W), x)

  private def shiftLeftTrunc(x: UInt, shamt: UInt, outWidth: Int): UInt = {
    require(outWidth > 0)
    val padded = extendUInt(x, outWidth)
    if (outWidth == 1) {
      Mux(shamt.orR, 0.U(1.W), padded)
    } else {
      val shiftWidth = log2Ceil(outWidth)
      val trimmedShamt = extendUInt(shamt, shiftWidth)
      val tooLarge =
        if (shamt.getWidth > shiftWidth)
          shamt(shamt.getWidth - 1, shiftWidth).orR
        else false.B
      Mux(
        tooLarge || trimmedShamt >= outWidth.U,
        0.U(outWidth.W),
        doShiftLeft(padded, trimmedShamt).asUInt
      )
    }
  }

  private def overflowResult(fmt: VfExp2Format, rm: UInt): UInt = {
    val toMaxFinite = rm === RTZ || rm === RDN
    Mux(toMaxFinite, fmt.maxFinite.U(fmt.width.W), fmt.inf.U(fmt.width.W))
  }

  private def specialResultFromKind(fmt: VfExp2Format, kind: UInt): UInt = {
    MuxLookup(kind, 0.U(fmt.width.W))(
      Seq(
        spSNaN -> fmt.canonicalNaN.U(fmt.width.W),
        spQNaN -> fmt.canonicalNaN.U(fmt.width.W),
        spSubnormal -> Cat(0.U(1.W), fmt.bias.U(fmt.expWidth.W), 0.U(fmt.fracWidth.W)),
        spPosInf -> fmt.inf.U(fmt.width.W),
        spNegInf -> 0.U(fmt.width.W)
      )
    )
  }

  private def specialFlagsFromKind(kind: UInt): UInt = {
    Mux(
      kind === spSNaN,
      "b10000".U(5.W),
      Mux(kind === spSubnormal, "b00001".U(5.W), 0.U(5.W))
    )
  }

  private def roundPositiveFromGRS(
      shifted: UInt,
      guard: Bool,
      sticky: Bool,
      rm: UInt
  ): (UInt, Bool) = {
    val inexact = guard || sticky
    val roundUp = MuxLookup(
      rm,
      guard && (sticky || shifted(0))
    )(
      Seq(
        RTZ -> false.B,
        RDN -> false.B,
        RUP -> inexact,
        RMM -> guard
      )
    )
    (shifted + roundUp, inexact)
  }

  private def shiftRightGRSNarrow(
      x: UInt,
      shamt: UInt,
      outWidth: Int
  ): (UInt, Bool, Bool) = {
    require(outWidth > 0 && outWidth <= x.getWidth)
    val extWidth = x.getWidth + 1
    val shiftWidth = log2Ceil(extWidth + 1)
    val shamtLow =
      if (shamt.getWidth >= shiftWidth) shamt(shiftWidth - 1, 0)
      else ZeroExt(shamt, shiftWidth)
    val shamtHigh =
      if (shamt.getWidth > shiftWidth)
        shamt(shamt.getWidth - 1, shiftWidth).orR
      else false.B
    val clampedShamt = Mux(
      shamtHigh || shamtLow > extWidth.U,
      extWidth.U(shiftWidth.W),
      shamtLow
    )

    // Appending zero makes bit 0 after the shift the guard bit. Process the
    // barrel from large to small shifts so each level can discard upper bits
    // that no remaining shift can move into the retained result.
    var data = Cat(x, 0.U(1.W))
    var sticky = false.B
    for (i <- (0 until shiftWidth).reverse) {
      val amount = 1 << i
      val dataWidth = data.getWidth
      val keepWidth = math.min(dataWidth, outWidth + amount)
      val doShift = clampedShamt(i)
      val dropped =
        if (amount >= dataWidth) data.orR else data(amount - 1, 0).orR
      val unshifted =
        if (keepWidth == dataWidth) data else data(keepWidth - 1, 0)
      val shifted =
        if (amount >= dataWidth) {
          0.U(keepWidth.W)
        } else {
          val available = dataWidth - amount
          val payloadWidth = math.min(available, keepWidth)
          val payload = data(amount + payloadWidth - 1, amount)
          if (payloadWidth == keepWidth) payload
          else Cat(0.U((keepWidth - payloadWidth).W), payload)
        }
      sticky = sticky || (doShift && dropped)
      data = Mux(doShift, shifted, unshifted)
    }

    (data(outWidth, 1), data(0), sticky)
  }

  private def shiftRightConstGRS(
      x: UInt,
      shamt: Int,
      outWidth: Int
  ): (UInt, Bool, Bool) = {
    require(shamt >= 0)
    require(outWidth > 0 && outWidth <= x.getWidth)
    val shiftedWide =
      if (shamt == 0) x
      else if (shamt >= x.getWidth) 0.U(x.getWidth.W)
      else Cat(0.U(shamt.W), x(x.getWidth - 1, shamt))
    val shifted =
      if (outWidth == x.getWidth) shiftedWide
      else shiftedWide(outWidth - 1, 0)
    val guard =
      if (shamt == 0) false.B
      else if (shamt <= x.getWidth) x(shamt - 1)
      else false.B
    val sticky =
      if (shamt <= 1) false.B
      else if (shamt <= x.getWidth) x(shamt - 2, 0).orR
      else x.orR
    (shifted, guard, sticky)
  }

  private def roundShiftRightPositive(
      x: UInt,
      shamt: UInt,
      rm: UInt,
      outWidth: Int
  ): (UInt, Bool) = {
    val (shifted, guard, sticky) = shiftRightGRSNarrow(x, shamt, outWidth)
    roundPositiveFromGRS(shifted, guard, sticky, rm)
  }

  private def roundShiftRightPositiveConst(
      x: UInt,
      shamt: Int,
      rm: UInt,
      outWidth: Int
  ): (UInt, Bool) = {
    val (shifted, guard, sticky) = shiftRightConstGRS(x, shamt, outWidth)
    roundPositiveFromGRS(shifted, guard, sticky, rm)
  }

  private def roundAndPackPositive(
      sigScaled: UInt,
      sigFracBits: Int,
      fracWidth: Int,
      expWidth: Int,
      bias: Int,
      maxExpField: BigInt,
      inf: BigInt,
      maxFinite: BigInt,
      canonicalNaN: BigInt,
      resultWidth: Int,
      k: SInt,
      rm: UInt,
      hasFracInput: Bool
  ): (UInt, UInt) = {
    val normalShift = sigFracBits - fracWidth
    val overflowSig = (BigInt(1) << (fracWidth + 1)).U
    val normalThreshold = (BigInt(1) << fracWidth).U

    val expCalcWidth = kWidth + 3
    val normalExp = k.pad(expCalcWidth) + bias.S(expCalcWidth.W)
    val (normalRoundedRaw, normalRoundInexact) =
      roundShiftRightPositiveConst(sigScaled, normalShift, rm, fracWidth + 2)
    val normalCarry = normalRoundedRaw >= overflowSig
    val normalRounded =
      Mux(normalCarry, normalRoundedRaw >> 1, normalRoundedRaw)
    val normalExpAdj =
      normalExp + Mux(normalCarry, 1.S(expCalcWidth.W), 0.S(expCalcWidth.W))
    val normalOverflow = normalExpAdj > maxExpField.S
    val normalResult = Cat(
      normalExpAdj.asUInt(expWidth - 1, 0),
      normalRounded(fracWidth - 1, 0)
    )

    val subShift =
      sigFracBits.S(expCalcWidth.W) - (k.pad(
        expCalcWidth
      ) + (bias - 1 + fracWidth).S(expCalcWidth.W))
    val (subRoundedRaw, subRoundInexact) =
      roundShiftRightPositive(sigScaled, subShift.asUInt, rm, fracWidth + 1)
    val subCarry = subRoundedRaw >= normalThreshold
    val subZero = subRoundedRaw === 0.U
    val subResult = Mux(
      subCarry,
      (1.U(expWidth.W) << fracWidth).asUInt,
      Cat(0.U(expWidth.W), subRoundedRaw(fracWidth - 1, 0))
    )
    val subUnderflow = !subCarry && !subZero && subRoundInexact
    val zeroUnderflow = subZero && subRoundInexact

    val result = Wire(UInt(resultWidth.W))
    val of = Wire(Bool())
    val uf = Wire(Bool())
    val nxRound = Wire(Bool())
    when(normalExp > 0.S) {
      val ovfRes = overflowResultInternal(rm, maxFinite, inf, resultWidth)
      result := Mux(normalOverflow, ovfRes, normalResult)
      of := normalOverflow
      uf := false.B
      nxRound := normalRoundInexact || normalOverflow
    }.otherwise {
      result := subResult
      of := false.B
      uf := subUnderflow || zeroUnderflow
      nxRound := subRoundInexact
    }

    val nx = hasFracInput || nxRound
    (result, Cat(false.B, false.B, of, uf, nx))
  }

  private def roundAndPackPositiveShared16(
      sigScaled: UInt,
      k: SInt,
      rm: UInt,
      hasFracInput: Bool,
      isBF16: Bool
  ): (UInt, UInt) = {
    require(hasBF16)
    require(fmtFP16.width == 16 && fmtBF16.width == 16)
    require(fmtFP16.fracWidth > fmtBF16.fracWidth)

    val commonSigFracBits = roundFracBits
    val expCalcWidth = kWidth + 3

    val selectedBias = Mux(
      isBF16,
      fmtBF16.bias.S(expCalcWidth.W),
      fmtFP16.bias.S(expCalcWidth.W)
    )
    val normalExp = k.pad(expCalcWidth) + selectedBias

    val normalRoundWidth = fmtFP16.fracWidth + 2
    val normalFracDelta = fmtFP16.fracWidth - fmtBF16.fracWidth
    val (fp16Shifted, fp16Guard, fp16Sticky) = shiftRightConstGRS(
      sigScaled,
      commonSigFracBits - fmtFP16.fracWidth,
      normalRoundWidth
    )
    val bf16Shifted = Cat(
      0.U(normalFracDelta.W),
      fp16Shifted(normalRoundWidth - 1, normalFracDelta)
    )
    val bf16Guard = fp16Shifted(normalFracDelta - 1)
    val bf16StickyFromRetained =
      if (normalFracDelta == 1) false.B
      else fp16Shifted(normalFracDelta - 2, 0).orR
    val bf16Sticky = bf16StickyFromRetained || fp16Guard || fp16Sticky
    val (normalRoundedRaw, normalRoundInexact) = roundPositiveFromGRS(
      Mux(isBF16, bf16Shifted, fp16Shifted),
      Mux(isBF16, bf16Guard, fp16Guard),
      Mux(isBF16, bf16Sticky, fp16Sticky),
      rm
    )
    val normalCarryThreshold = Mux(
      isBF16,
      (BigInt(1) << (fmtBF16.fracWidth + 1)).U(normalRoundWidth.W),
      (BigInt(1) << (fmtFP16.fracWidth + 1)).U(normalRoundWidth.W)
    )
    val normalCarry = normalRoundedRaw >= normalCarryThreshold
    val normalRounded =
      Mux(normalCarry, normalRoundedRaw >> 1, normalRoundedRaw)
    val normalExpAdj =
      normalExp + Mux(normalCarry, 1.S(expCalcWidth.W), 0.S(expCalcWidth.W))
    val selectedMaxExp = Mux(
      isBF16,
      fmtBF16.maxExpField.U(expCalcWidth.W),
      fmtFP16.maxExpField.U(expCalcWidth.W)
    ).asSInt
    val normalOverflow = normalExpAdj > selectedMaxExp
    val fp16NormalResult = Cat(
      0.U(1.W),
      normalExpAdj.asUInt(fmtFP16.expWidth - 1, 0),
      normalRounded(fmtFP16.fracWidth - 1, 0)
    )
    val bf16NormalResult = Cat(
      0.U(1.W),
      normalExpAdj.asUInt(fmtBF16.expWidth - 1, 0),
      normalRounded(fmtBF16.fracWidth - 1, 0)
    )
    val normalResult = Mux(isBF16, bf16NormalResult, fp16NormalResult)
    val selectedMaxFinite = Mux(
      isBF16,
      fmtBF16.maxFinite.U(fmtBF16.width.W),
      fmtFP16.maxFinite.U(fmtFP16.width.W)
    )
    val selectedInf = Mux(
      isBF16,
      fmtBF16.inf.U(fmtBF16.width.W),
      fmtFP16.inf.U(fmtFP16.width.W)
    )
    val overflowResult =
      Mux(rm === RTZ || rm === RDN, selectedMaxFinite, selectedInf)

    val selectedSubOffset = Mux(
      isBF16,
      (fmtBF16.bias - 1 + fmtBF16.fracWidth).S(expCalcWidth.W),
      (fmtFP16.bias - 1 + fmtFP16.fracWidth).S(expCalcWidth.W)
    )
    val subShift =
      commonSigFracBits.S(expCalcWidth.W) -
        (k.pad(expCalcWidth) + selectedSubOffset)
    val subRoundWidth = fmtFP16.fracWidth + 1
    val (subRoundedRaw, subRoundInexact) = roundShiftRightPositive(
      sigScaled,
      subShift.asUInt,
      rm,
      subRoundWidth
    )
    val subCarryThreshold = Mux(
      isBF16,
      (BigInt(1) << fmtBF16.fracWidth).U(subRoundWidth.W),
      (BigInt(1) << fmtFP16.fracWidth).U(subRoundWidth.W)
    )
    val subCarry = subRoundedRaw >= subCarryThreshold
    val subZero = subRoundedRaw === 0.U
    val fp16SubResult = Mux(
      subCarry,
      (BigInt(1) << fmtFP16.fracWidth).U(fmtFP16.width.W),
      Cat(
        0.U((fmtFP16.expWidth + 1).W),
        subRoundedRaw(fmtFP16.fracWidth - 1, 0)
      )
    )
    val bf16SubResult = Mux(
      subCarry,
      (BigInt(1) << fmtBF16.fracWidth).U(fmtBF16.width.W),
      Cat(
        0.U((fmtBF16.expWidth + 1).W),
        subRoundedRaw(fmtBF16.fracWidth - 1, 0)
      )
    )
    val subResult = Mux(isBF16, bf16SubResult, fp16SubResult)
    val subUnderflow = !subCarry && !subZero && subRoundInexact
    val zeroUnderflow = subZero && subRoundInexact

    val result = Wire(UInt(fmtFP16.width.W))
    val of = Wire(Bool())
    val uf = Wire(Bool())
    val nxRound = Wire(Bool())
    when(normalExp > 0.S) {
      result := Mux(normalOverflow, overflowResult, normalResult)
      of := normalOverflow
      uf := false.B
      nxRound := normalRoundInexact || normalOverflow
    }.otherwise {
      result := subResult
      of := false.B
      uf := subUnderflow || zeroUnderflow
      nxRound := subRoundInexact
    }

    val nx = hasFracInput || nxRound
    (result, Cat(false.B, false.B, of, uf, nx))
  }

  private def overflowResultInternal(
      rm: UInt,
      maxFinite: BigInt,
      inf: BigInt,
      resultWidth: Int
  ): UInt = {
    val toMaxFinite = rm === RTZ || rm === RDN
    Mux(toMaxFinite, maxFinite.U(resultWidth.W), inf.U(resultWidth.W))
  }

  // Stage 1 S1 helper: compute per-format parameters for a given source lane
  private def computeS1ForFmt(
      src: UInt,
      fmt: VfExp2Format,
      coeffA: Option[Vec[UInt]]
  ): (UInt, Bool, SInt, UInt, UInt, UInt) = {
    val exp = src(fmt.fracWidth + fmt.expWidth - 1, fmt.fracWidth)
    val frac = src(fmt.fracWidth - 1, 0)
    val sign = src(fmt.width - 1)

    val expIsZero = exp === 0.U
    val expIsOnes = exp.andR
    val fracNotZero = frac.orR
    val isSubnormal = expIsZero && fracNotZero
    val isInf = expIsOnes && !fracNotZero
    val isNaN = expIsOnes && fracNotZero
    val isSNaN = isNaN && !frac(fmt.fracWidth - 1)

    val sig = Mux(expIsZero, 0.U(1.W) ## frac, 1.U(1.W) ## frac)

    // k only needs the saturated magnitude floor(abs(x)) in [0, 255].
    // Decode the <1 and >=256 regions from exp, and use a narrow right
    // shifter only for unbiased exponents 0..7. This removes the signed-p
    // arithmetic, left barrel and overflow cone from the S1 register inputs.
    val intMag = Wire(UInt(kWidth.W))
    val belowOne = expIsZero || exp < fmt.bias.U
    val intMagSaturates = exp >= (fmt.bias + kWidth - 1).U
    val intShiftWidth = log2Ceil(fmt.fracWidth + 1)
    val intRightShift =
      ((fmt.bias + fmt.fracWidth).U - exp)(intShiftWidth - 1, 0)
    val intFromSig = sig >> intRightShift
    when(belowOne) {
      intMag := 0.U
    }.elsewhen(intMagSaturates) {
      intMag := ((BigInt(1) << (kWidth - 1)) - 1).U
    }.otherwise {
      intMag := ZeroExt(intFromSig, kWidth)
    }

    // fracQ = fractional(x) * 2^tFracBits. Decode the three shift regions
    // directly from the raw exponent. This keeps the coefficient address off
    // the signed p -> fracScaleShift -> negate chain.
    val integerExpThreshold = fmt.bias + fmt.fracWidth
    val fracShiftThreshold = fmt.bias + fmt.fracWidth - fmt.tFracBits
    require(fracShiftThreshold > 0)
    val normalInteger = !expIsZero && exp >= integerExpThreshold.U
    val leftShiftRegion = !expIsZero && exp >= fracShiftThreshold.U
    val roundedRightShift = !leftShiftRegion
    val fracQPos = Wire(UInt(fmt.tFracBits.W))
    when(normalInteger) {
      fracQPos := 0.U
    }.elsewhen(leftShiftRegion) {
      fracQPos := shiftLeftTrunc(
        sig,
        exp - fracShiftThreshold.U,
        fmt.tFracBits
      )
    }.otherwise {
      val rightShift = Mux(
        expIsZero,
        (fracShiftThreshold - 1).U,
        fracShiftThreshold.U - exp
      )
      // Positive RMM increments exactly when the guard bit is set.
      val qg = Cat(sig, 0.U(1.W)) >> rightShift
      val posRounded = qg(qg.getWidth - 1, 1) + qg(0)
      fracQPos := ZeroExt(posRounded, fmt.tFracBits)
    }

    // In the exact left-shift region, fracQPos is zero iff the input has no
    // fractional part. In the rounded right-shift region every nonzero sig
    // is fractional even when it rounds to zero.
    val hasFracExact =
      !normalInteger && (fracQPos.orR || (roundedRightShift && sig.orR))

    val k = Wire(SInt(kWidth.W))
    when(!sign.asBool) {
      k := intMag.asSInt
    }.otherwise {
      k := Mux(hasFracExact, -(intMag + 1.U).asSInt, -intMag.asSInt)
    }

    // Split the negative modulo subtraction at the segment boundary. With a
    // nonzero local part, the negative segment is just bitwise-not(posSegIdx);
    // only the exact-boundary case needs the short increment carry chain.
    val posSegIdx =
      fracQPos(fmt.tFracBits - 1, fmt.tFracBits - fmt.segmentBits)
    val posLocalT = fracQPos(fmt.tFracBits - fmt.segmentBits - 1, 0)
    val negLocalTWide = (~posLocalT).asUInt +& 1.U
    val invertedSeg = (~posSegIdx).asUInt
    val incrementedSeg = invertedSeg +& 1.U
    val roundedNegativeWrap =
      roundedRightShift && sig.orR && !fracQPos.orR
    val negSegIdx = Mux(
      roundedNegativeWrap,
      Fill(fmt.segmentBits, 1.U(1.W)).asUInt,
      Mux(
        posLocalT.orR,
        invertedSeg,
        incrementedSeg(fmt.segmentBits - 1, 0)
      )
    )
    val negLocalT = Mux(
      roundedNegativeWrap,
      Fill(posLocalT.getWidth, 1.U(1.W)).asUInt,
      negLocalTWide(posLocalT.getWidth - 1, 0)
    )
    val segIdx = Mux(sign.asBool, negSegIdx, posSegIdx)
    val localT = Mux(sign.asBool, negLocalT, posLocalT)

    val specialKind = WireDefault(spNone)
    when(isSNaN) {
      specialKind := spSNaN
    }.elsewhen(isNaN) {
      specialKind := spQNaN
    }.elsewhen(isSubnormal) {
      specialKind := spSubnormal
    }.elsewhen(isInf && !sign.asBool) {
      specialKind := spPosInf
    }.elsewhen(isInf && sign.asBool) {
      specialKind := spNegInf
    }

    // Only A is consumed in the following multiplier stage. B and C are
    // looked up later from the pipelined segment index, removing two ROM
    // selection cones from the input-to-S1 paths.
    val selectedCoeffA = coeffA.map { table =>
      // At an exact segment boundary localT is zero, so A is multiplied by
      // zero and its index is irrelevant. roundedNegativeWrap also implies a
      // zero posSegIdx. Therefore the A address is simply sign-controlled bit
      // inversion; the exact segIdx above is retained for later B/C lookups.
      // Keep the sign-controlled inversion as an explicit narrow node before
      // Vec indexing. Older Verilator versions widen an XOR that is inlined into
      // a packed-array index; dontTouch preserves this width boundary.
      val coeffASegIdx = Mux(sign.asBool, (~posSegIdx).asUInt, posSegIdx)
      dontTouch(coeffASegIdx)
      table(coeffASegIdx)
    }.getOrElse(0.U)

    (specialKind,
      hasFracExact,
      k,
      localT,
      segIdx,
      selectedCoeffA)
  }

  val fireS1 = GatedValidRegNext(io.fire)
  val fireS2 = GatedValidRegNext(fireS1)
  val fireS3 = GatedValidRegNext(fireS2)
  val fireS4 = GatedValidRegNext(fireS3)
  val fireS5 = GatedValidRegNext(fireS4)
  val rmS1 = RegEnable(io.rm, io.fire)
  val rmS2 = RegEnable(rmS1, fireS1)
  val rmS3 = RegEnable(rmS2, fireS2)
  val rmS4 = RegEnable(rmS3, fireS3)
  val rmS5 = RegEnable(rmS4, fireS4)

  val isBF16_S1: Option[Bool] = if (hasBF16) Some(RegEnable(io.isBF16, io.fire)) else None
  val isBF16_S2: Option[Bool] = if (hasBF16) Some(RegEnable(isBF16_S1.get, fireS1)) else None
  val isBF16_S3: Option[Bool] = if (hasBF16) Some(RegEnable(isBF16_S2.get, fireS2)) else None
  val isBF16_S4: Option[Bool] = if (hasBF16) Some(RegEnable(isBF16_S3.get, fireS3)) else None
  val isBF16_S5: Option[Bool] = if (hasBF16) Some(RegEnable(isBF16_S4.get, fireS4)) else None

  // These are mutually exclusive elaboration branches: pipe16 contains no
  // Horner multipliers, and the standalone FP32 pipe contains no line tables.
  private def polyTable(field: ((Int, Int, Int)) => Int): Option[Vec[UInt]] =
    if (hasBF16) None else Some(VecInit(fmtFP16.coeffs.map(row => field(row).U(coeffWidth.W))))
  private val coeffA = polyTable(_._1)
  private val coeffB = polyTable(_._2)
  private val coeffC = polyTable(_._3)

  private val lineTables = fmtBF16Opt.map { bf =>
    import VfExp2NarrowLines._
    val half = fit(fmtFP16, 0)
    val bfloat = fit(bf, bfShift)
    require(half.size == 512 && bfloat.size == 128 && fmtFP16.fracWidth - bf.fracWidth == bfShift)
    val rows = half ++ bfloat
    val lowMask = (1 << scaleBits) - 1
    (VecInit(rows.map(_.slope.U(slopeBits.W))),
     VecInit(rows.map(r => (r.base & lowMask).U(scaleBits.W))),
     VecInit(rows.map(r => (r.base >> scaleBits).U((fmtFP16.fracWidth + 1).W))))
  }

  // The original single-format S1-S5 Horner arithmetic (FP32).
  private def polynomialSig(local: UInt, seg: UInt, a: UInt): UInt = {
    val local1 = RegEnable(local, io.fire)
    val addr1 = RegEnable(seg, io.fire)
    val a1 = RegEnable(a, io.fire)
    val hi2 = RegEnable(((a1 * local1) >> tFracBits).pad(productHiWidth), fireS1)
    val b2 = RegEnable(coeffB.get(addr1), fireS1)
    val local2 = RegEnable(local1, fireS1)
    val addr2 = RegEnable(addr1, fireS1)
    val h3 = RegEnable((hi2 +& b2) >> 1, fireS2)
    val local3 = RegEnable(local2, fireS2)
    val addr3 = RegEnable(addr2, fireS2)
    val product = h3 * local3
    val hi4 = RegEnable(product >> (tFracBits - 1), fireS3)
    val tail4 = RegEnable(product(tFracBits - 2, 0).orR, fireS3)
    val c4 = RegEnable(coeffC.get(addr3), fireS3)
    val sum = c4 + hi4
    val guardBit = fmtFP16.coeffFracBits - fmtFP16.fracWidth - 1
    val sticky = if (guardBit == 0) tail4 else tail4 || sum(guardBit - 1, 0).orR
    RegEnable(Cat(sum(fmtFP16.coeffFracBits, guardBit), sticky), fireS4)
  }

  private def lineSig(halfLocal: UInt, halfSeg: UInt, bfLocal: UInt, bfSeg: UInt): UInt = {
    import VfExp2NarrowLines._
    val (slopes, lowBases, highBases) = lineTables.get
    val halfRow = Cat(halfSeg, halfLocal(halfLocal.getWidth - 1, xBits))
    val bfRow = Cat(bfSeg, bfLocal(bfLocal.getWidth - 1, xBits - bfShift))
    // The format tag selects rows 512..639; exclude it from the sticky test.
    val addr1 = RegEnable(Cat(io.isBF16, Mux(io.isBF16, bfRow, halfRow)), io.fire)
    val x1 = RegEnable(Mux(io.isBF16, bfLocal(xBits - bfShift - 1, 0) << bfShift,
      halfLocal(xBits - 1, 0)), io.fire)
    val sticky2 = RegEnable(addr1(halfRow.getWidth - 1, 0).orR || x1.orR, fireS1)
    val slope2 = RegEnable(slopes(addr1), fireS1)
    val x2 = RegEnable(x1, fireS1)
    val addr2 = RegEnable(addr1, fireS1)
    val product3 = RegEnable(slope2 * x2, fireS2)
    val baseLow3 = RegEnable(lowBases(addr2), fireS2)
    val addr3 = RegEnable(addr2, fireS2)
    val sticky3 = RegEnable(sticky2, fireS2)
    val carry4 = RegEnable((baseLow3 +& product3) >> scaleBits, fireS3)
    val baseHigh4 = RegEnable(highBases(addr3), fireS3)
    val sticky4 = RegEnable(sticky3, fireS3)
    val bits = baseHigh4 + carry4 // fraction and guard in the selected format
    val halfSig = Cat(1.U(1.W), bits, sticky4)
    val bfSig = Cat(1.U(1.W), bits(fmtBF16.fracWidth, 0), sticky4) << bfShift
    RegEnable(Mux(isBF16_S4.get, bfSig, halfSig), fireS4)
  }

  private def toStage5[T <: Data](value: T): T =
    Seq(io.fire, fireS1, fireS2, fireS3, fireS4).foldLeft(value)((v, en) => RegEnable(v, en))

  val stage5SpecialKind = Wire(Vec(laneCount, UInt(specialKindWidth.W)))
  val stage5HasFrac = Wire(Vec(laneCount, Bool()))
  val stage5K = Wire(Vec(laneCount, SInt(kWidth.W)))
  val stage5SigScaled = Wire(Vec(laneCount, UInt(sigScaledWidth.W)))
  for (lane <- 0 until laneCount) {
    val src = io.src(lane)
    val (kind, frac, k, local, seg, a) = computeS1ForFmt(src, fmtFP16, coeffA)
    val (kindIn, fracIn, kIn, sig5) = if (hasBF16) {
      val (bk, bf, be, bl, bs, _) = computeS1ForFmt(src, fmtBF16, None)
      (Mux(io.isBF16, bk, kind), Mux(io.isBF16, bf, frac), Mux(io.isBF16, be, k),
       lineSig(local, seg, bl, bs))
    } else (kind, frac, k, polynomialSig(local, seg, a))
    stage5SpecialKind(lane) := toStage5(kindIn)
    stage5HasFrac(lane) := toStage5(fracIn)
    stage5K(lane) := toStage5(kIn)
    stage5SigScaled(lane) := sig5
  }

  // Stage 6: shared FP16/BF16 rounding; FP32 uses the single-format path
  val resultNext = Wire(Vec(laneCount, UInt(fmtFP16.width.W)))
  val flagsNext = Wire(Vec(laneCount, UInt(5.W)))

  for (lane <- 0 until laneCount) {
    val specialKind = stage5SpecialKind(lane)
    val isSpecial = specialKind =/= spNone
    val specialFlags = specialFlagsFromKind(specialKind)

    if (hasBF16) {
      val isBF16 = isBF16_S5.get
      val (finiteResult, finiteFlags) = roundAndPackPositiveShared16(
        stage5SigScaled(lane),
        stage5K(lane),
        rmS5,
        stage5HasFrac(lane),
        isBF16
      )
      val specialResult = Mux(
        isBF16,
        specialResultFromKind(fmtBF16, specialKind),
        specialResultFromKind(fmtFP16, specialKind)
      )
      resultNext(lane) := Mux(isSpecial, specialResult, finiteResult)
      flagsNext(lane) := Mux(isSpecial, specialFlags, finiteFlags)
    } else {
      val (finiteResult, finiteFlags) = roundAndPackPositive(
        stage5SigScaled(lane),
        roundFracBits,
        fmtFP16.fracWidth,
        fmtFP16.expWidth,
        fmtFP16.bias,
        fmtFP16.maxExpField,
        fmtFP16.inf,
        fmtFP16.maxFinite,
        fmtFP16.canonicalNaN,
        fmtFP16.width,
        stage5K(lane),
        rmS5,
        stage5HasFrac(lane)
      )
      val specialResult = specialResultFromKind(fmtFP16, specialKind)
      resultNext(lane) := Mux(isSpecial, specialResult, finiteResult)
      flagsNext(lane) := Mux(isSpecial, specialFlags, finiteFlags)
    }
  }

  io.result := RegEnable(
    resultNext,
    VecInit(Seq.fill(laneCount)(0.U(fmtFP16.width.W))),
    fireS5
  )
  io.fflags := RegEnable(
    flagsNext,
    VecInit(Seq.fill(laneCount)(0.U(5.W))),
    fireS5
  )
}

class VfExp2(width: Int = 64) extends Module {
  require(width == 64)

  val io = IO(new Bundle {
    val fire = Input(Bool())
    val src = Input(UInt(width.W))
    val opType = Input(UInt(8.W))
    val sew = Input(UInt(2.W))
    val rm = Input(UInt(3.W))
    val result = Output(UInt(width.W))
    val fflags = Output(UInt(20.W))
    val valid = Output(Bool())
  })

  private val isFpVfexp2 = io.opType === VfexpType.vfexp2
  private val isBf16Vfexp2 = io.opType === VfexpType.vfexp2bf16
  private val isVfexp2 = isFpVfexp2 || isBf16Vfexp2
  private val vfexp2Fire = io.fire && isVfexp2

  private val lanes16 = io.src.asTypeOf(Vec(4, UInt(16.W)))
  private val lanes32 = io.src.asTypeOf(Vec(2, UInt(32.W)))

  private val pipe16 = Module(new VfExp2Pipe(VfExp2Tables.fp16, Some(VfExp2Tables.bf16), 4))
  private val fp32Pipe = Module(new VfExp2Pipe(VfExp2Tables.fp32, None, 2))

  pipe16.io.fire := vfexp2Fire
  pipe16.io.src := lanes16
  pipe16.io.rm := io.rm
  pipe16.io.isBF16 := isBf16Vfexp2

  fp32Pipe.io.fire := vfexp2Fire
  fp32Pipe.io.src := lanes32
  fp32Pipe.io.rm := io.rm
  fp32Pipe.io.isBF16 := false.B

  val fireS1 = GatedValidRegNext(vfexp2Fire)
  val fireS2 = GatedValidRegNext(fireS1)
  val fireS3 = GatedValidRegNext(fireS2)
  val fireS4 = GatedValidRegNext(fireS3)
  val fireS5 = GatedValidRegNext(fireS4)

  io.valid := fireS5

  val sewS1 = RegEnable(io.sew, vfexp2Fire)
  val sewS2 = RegEnable(sewS1, fireS1)
  val sewS3 = RegEnable(sewS2, fireS2)
  val sewS4 = RegEnable(sewS3, fireS3)
  val sewS5 = RegEnable(sewS4, fireS4)
  val sewS6 = RegEnable(sewS5, fireS5)

  private val result16 =
    pipe16.io.result(3) ## pipe16.io.result(2) ## pipe16.io.result(1) ## pipe16.io.result(0)
  private val fp32Result = fp32Pipe.io.result(1) ## fp32Pipe.io.result(0)

  private val flags16 =
    pipe16.io.fflags(3) ## pipe16.io.fflags(2) ## pipe16.io.fflags(1) ## pipe16.io.fflags(0)
  private val fp32Flags =
    0.U(10.W) ## fp32Pipe.io.fflags(1) ## fp32Pipe.io.fflags(0)

  private val isFp32S6 = sewS6 === 2.U
  io.result := Mux(isFp32S6, fp32Result, result16)
  io.fflags := Mux(isFp32S6, fp32Flags, flags16)
}
