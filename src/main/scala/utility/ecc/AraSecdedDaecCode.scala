package utility.ecc

import chisel3._
import chisel3.util._
import utility.Decoding

/** The source's exact DAEC matrices (SV for 64/512, complete H matrices for 16/128/256).
  * Adjacency is in SOURCE order: check bits first, then data bits (not Cat(ecc,data) order).
  */
class AraSecdedDaecCode(bits: Option[Int] = None) extends AraCode("ara_secded_daec", bits) {
  override def supportedDataBits: Seq[Int] = Seq(16, 64, 128, 256, 512)
  def canDetect = true
  def canCorrect = true
  protected def checkBits(k: Int): Int = rows(k).size
  private def rows(k: Int): Seq[BigInt] = AraDaecMatrices.rows(k)
  private def columns(k: Int): Seq[BigInt] = {
    val r = checkBits(k)
    (0 until r).map(j => BigInt(1) << j) ++ (0 until k).map(i =>
      rows(k).zipWithIndex.foldLeft(BigInt(0)) { case (column, (row, j)) =>
        if (row.testBit(i)) column.setBit(j) else column
      })
  }
  private def patterns(k: Int): (Seq[BigInt], Seq[BigInt]) = {
    val singles = columns(k)
    val pairs = singles.zip(singles.tail).map { case (left, right) => left ^ right }
    val result = singles ++ pairs
    require(result.distinct.size == result.size && !result.contains(BigInt(0)), "Ambiguous source DAEC matrix")
    (singles, pairs)
  }
  private def poisonMask(k: Int): BigInt = {
    val r = checkBits(k)
    val (singles, pairs) = patterns(k)
    val known = (singles ++ pairs).toSet
    (for(a <- 0 until r; b <- a + 1 until r if !known((BigInt(1) << a) ^ (BigInt(1) << b)))
      yield (BigInt(1) << a) | (BigInt(1) << b)).head
  }
  def encode(x: UInt, poison: Bool = false.B): UInt = {
    val k = x.getWidth
    val r = width(k) - k
    Cat(LinearEcc.parityRows(x, rows(k)) ^ Mux(poison, poisonMask(k).U(r.W), 0.U(r.W)), x)
  }
  private class Correction(data: UInt, syndrome: UInt) extends Decoding {
    private val k = data.getWidth
    private val r = syndrome.getWidth
    private val (singles, pairs) = patterns(k)
    private val singleHits = singles.map(s => syndrome === s.U(r.W))
    private val pairHits = pairs.map(s => syndrome === s.U(r.W))
    // In source order a bit belongs to exactly two adjacent pairs, or one at either endpoint.
    private val mask = VecInit(singleHits.indices.map { i =>
      val left = if (i == 0) false.B else pairHits(i - 1)
      val right = if (i == pairHits.size) false.B else pairHits(i)
      singleHits(i) || left || right
    }).asUInt
    val single = VecInit(singleHits).asUInt.orR
    val adjacentDouble = VecInit(pairHits).asUInt.orR
    val correctable = single || adjacentDouble
    val uncorrectable = syndrome.orR && !correctable
    val uncorrected = data
    override val usableCorrectionMask = mask(k + r - 1, r)
    val corrected = data ^ usableCorrectionMask
    def correctedChecks(received: UInt): UInt = received ^ mask(r - 1, 0)
  }

  private[ecc] def decodeChecks(word: UInt, k: Int): UInt =
    LinearEcc.syndrome(word, k, rows(k))

  private[ecc] def decodeChecked(data: UInt, syndrome: UInt): Decoding =
    new Correction(data, syndrome)

  def decode(y: UInt): AraDecoding = new AraDecoding {
    private val k = payloadBits(y)
    private val r = checkBits(k)
    val uncorrected = y(k - 1, 0)
    private val received = y(k + r - 1, k)
    val ecc = LinearEcc.parityRows(uncorrected, rows(k))
    private val correction = new Correction(uncorrected, ecc ^ received)
    val single = correction.single
    val adjacentDouble = correction.adjacentDouble
    val double = adjacentDouble
    val correctable = correction.correctable
    val uncorrectable = correction.uncorrectable
    override def usableCorrectionMask = correction.usableCorrectionMask
    val corrected = correction.corrected
    val correctedEcc = correction.correctedChecks(received)
  }
}
