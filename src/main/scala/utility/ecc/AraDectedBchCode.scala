package utility.ecc

import chisel3._
import chisel3.util._
import utility.Decoding

/** Extended, shortened t=2 BCH code matching ecc_dected_bch_{16,64,128,256,512}.sv.
  * The RTL enumerates every one/two-error syndrome. This circuit recognizes the identical set using the
  * two-error locator equation and parallel Chien evaluation, avoiding an O(n^2) case table.
  * All polynomial/matrix construction below is Scala elaboration, not sequential hardware.
  */
class AraDectedBchCode(bits: Option[Int] = None) extends AraCode("ara_dected_bch", bits) {
  override def supportedDataBits: Seq[Int] = Seq(16, 64, 128, 256, 512)
  def canDetect = true
  def canCorrect = true
  private case class Params(m: Int, primitive: Int, generator: BigInt) {
    val r: Int = 2 * m
    val fieldMask: Int = (1 << m) - 1
    def multiply(a: Int, b: Int): Int = {
      var x = a; var y = b; var out = 0
      while (y != 0) {
        if ((y & 1) != 0) out ^= x
        y >>= 1; x <<= 1
        if ((x & (1 << m)) != 0) x ^= primitive
      }
      out & fieldMask
    }
    val powers: IndexedSeq[Int] = Iterator.iterate(1)(x => multiply(x, 2)).take(fieldMask).toIndexedSeq
    def alpha(power: Int): Int = powers(power % fieldMask)
    private def linear(x: UInt, columns: Seq[Int]): UInt =
      LinearEcc.parityRows(x, LinearEcc.rowsFromColumns(columns.map(BigInt(_)), m))

    private lazy val basis = (0 until m).map(j => 1 << j)
    private lazy val squaredBasis = basis.map(b => multiply(b, b))
    private lazy val crossTerms = for (i <- 0 until m; j <- 0 until i) yield (i, j)
    private lazy val cubeColumns = basis.indices.map(i => multiply(basis(i), squaredBasis(i))) ++
      crossTerms.map { case (i, j) => multiply(squaredBasis(i), basis(j)) ^ multiply(squaredBasis(j), basis(i)) }

    // Squaring is linear. In x^3, each unordered bit pair needs one product.
    // The diagonal terms are linear because each input is one bit.
    def cube(x: UInt): UInt = linear(
      VecInit(x.asBools ++ crossTerms.map { case (i, j) => x(i) && x(j) }).asUInt, cubeColumns)

    def locators(k: Int): Seq[Int] =
      (0 until k).map(i => alpha(r + k - 1 - i)) ++ (0 until r).map(j => alpha(r - 1 - j))

    // A codeword and its remainder agree at the two generator roots. Check
    // that those evaluations also distinguish every degree-<r remainder.
    private lazy val validEvaluation: Unit = {
      val monic = generator.setBit(r)
      require(Seq(1, 3).forall(e => (0 to r).filter(monic.testBit).map(i => alpha(e * i)).reduce(_ ^ _) == 0),
        "BCH evaluation points must be generator roots")
      val remainderBasis = (0 until r).map(i => alpha(i) | (alpha(3 * i) << m))
        .foldLeft(Vector.empty[Int]) { (rows, column) =>
          val reduced = rows.foldLeft(column)((x, row) => math.min(x, x ^ row))
          if (reduced == 0) rows else rows :+ reduced
        }
      require(remainderBasis.size == r, "BCH evaluations must distinguish every remainder")
    }

    def evaluate(word: UInt, locators: Seq[Int]): (UInt, UInt) = {
      validEvaluation
      (linear(word, locators), linear(word, locators.map(a => multiply(multiply(a, a), a))))
    }

    // Collapse x*z^2 + x^2*z into one binary linear projection per locator z.
    def pairProjection(x: UInt, z: Int): UInt = {
      val zSquared = multiply(z, z)
      linear(x, basis.indices.map(i => multiply(basis(i), zSquared) ^ multiply(squaredBasis(i), z)))
    }

    def encodeColumns(k: Int): Seq[BigInt] = {
      val mask = (BigInt(1) << r) - 1
      val lower = generator & mask
      def step(value: BigInt): BigInt = ((value << 1) & mask) ^ (if (value.testBit(r - 1)) lower else BigInt(0))
      Iterator.iterate(lower)(step).take(k).toSeq.reverse.map(value =>
        (0 until r).foldLeft(BigInt(0))((v, j) => if (value.testBit(r - 1 - j)) v.setBit(j) else v))
    }
  }
  private def params(k: Int): Params = k match {
    case 16 => Params(5, 0x25, BigInt("769", 16))
    case 64 => Params(7, 0x83, BigInt("547d", 16))
    case 128 => Params(8, 0x11d, BigInt("16f63", 16))
    case 256 => Params(9, 0x211, BigInt("495c9", 16))
    case 512 => Params(10, 0x409, BigInt("101877", 16))
  }
  protected def checkBits(k: Int): Int = params(k).r + 1
  def encode(x: UInt, poison: Bool = false.B): UInt = {
    val k = x.getWidth
    val r = width(k) - k
    val p = params(k)
    val rows = LinearEcc.rowsFromColumns(p.encodeColumns(k), p.r)
    val check = LinearEcc.parityRows(x, rows)
    // Two BCH check errors plus overall parity: weight 3, detected rather than corrected.
    val poisonMask = (BigInt(1) << (r - 1)) | 3
    Cat(Cat(LinearEcc.overallCheck(x, rows), check) ^ Mux(poison, poisonMask.U(r.W), 0.U(r.W)), x)
  }

  private class Evaluation(m: Int) extends Bundle {
    val s1 = UInt(m.W)
    val s3 = UInt(m.W)
    val odd = Bool()
  }

  private def evaluate(word: UInt, p: Params, locators: Seq[Int]): Evaluation = {
    val result = Wire(new Evaluation(p.m))
    val (s1, s3) = p.evaluate(word(word.getWidth - 2, 0), locators)
    result.s1 := s1
    result.s3 := s3
    result.odd := word.xorR
    result
  }

  // The correction mask is packed in the same order as the encoded word.
  private case class Correction(mask: UInt, correctable: Bool, uncorrectable: Bool, single: Bool)

  private def atLeastTwo(hits: Seq[Bool]): Bool = {
    def combine(group: Seq[Bool]): (Bool, Bool) = {
      if (group.size == 1) (group.head, false.B)
      else {
        val (left, right) = group.splitAt(group.size / 2)
        val (leftHit, leftPair) = combine(left)
        val (rightHit, rightPair) = combine(right)
        (leftHit || rightHit, leftPair || rightPair || (leftHit && rightHit))
      }
    }
    combine(hits)._2
  }

  private def locate(syndrome: Evaluation, p: Params, locators: Seq[Int]): Correction = {
    val s1 = syndrome.s1
    val nonzero = s1.orR || syndrome.s3.orR
    val delta = syndrome.s3 ^ p.cube(s1)
    val singleRelation = !delta.orR
    val singleMask = VecInit(locators.map(a => s1 === a.U(p.m.W))).asUInt
    // For roots a,b: s1=a+b, s3=a^3+b^3; s1*z^2+s1^2*z+s3+s1^3=0.
    val pairMask = VecInit(locators.map(a => p.pairProjection(s1, a) === delta)).asUInt
    val knownSingle = singleRelation && singleMask.orR
    // With nonzero s1 the polynomial is quadratic. Distinct locators can
    // yield at most two hits. A balanced two-hit reduction avoids a serial scan.
    val correctPair = !syndrome.odd && !singleRelation && s1.orR && atLeastTwo(pairMask.asBools)
    val globalOnly = !nonzero && syndrome.odd
    val correctGlobal = globalOnly || (knownSingle && !syndrome.odd)
    val correctable = globalOnly || knownSingle || correctPair
    val uncorrectable = (nonzero || syndrome.odd) && !correctable
    // A missing single locator already yields an all-zero mask. The payload
    // correction can bypass the full-mask reduction used for reporting CE.
    val correction = Mux(singleRelation, singleMask, 0.U) | Mux(correctPair, pairMask, 0.U)
    Correction(Cat(correctGlobal, correction), correctable, uncorrectable,
      globalOnly || (knownSingle && syndrome.odd))
  }

  def decode(y: UInt): AraDecoding = {
    val k = payloadBits(y)
    val p = params(k)
    val locators = p.locators(k)
    val correction = locate(evaluate(y, p, locators), p, locators)
    new AraDecoding {
      val uncorrected = y(k - 1, 0)
      val ecc = encode(uncorrected)(y.getWidth - 1, k)
      val corrected = uncorrected ^ correction.mask(k - 1, 0)
      override def usableCorrectionMask = correction.mask(k - 1, 0)
      val correctedEcc = y(y.getWidth - 1, k) ^ correction.mask(y.getWidth - 1, k)
      val correctable = correction.correctable
      val uncorrectable = correction.uncorrectable
      val single = correction.single
      val double = correctable && !single
      val adjacentDouble = false.B
    }
  }

  private[ecc] def decodeChecks(word: UInt, k: Int): UInt = {
    val p = params(k)
    evaluate(word, p, p.locators(k)).asUInt
  }

  private[ecc] def decodeChecked(data: UInt, checks: UInt): Decoding = {
    val k = data.getWidth
    val p = params(k)
    val correction = locate(checks.asTypeOf(new Evaluation(p.m)), p, p.locators(k))
    new Decoding {
      val uncorrected = data
      val corrected = data ^ correction.mask(k - 1, 0)
      // The locator emits no payload flips unless it has an accepted root set.
      override def usableCorrectionMask = correction.mask(k - 1, 0)
      val correctable = correction.correctable
      val uncorrectable = correction.uncorrectable
    }
  }
}
