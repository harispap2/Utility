// Copyright lowRISC contributors (OpenTitan project).
// SPDX-License-Identifier: Apache-2.0
package utility.ecc

import chisel3._
import chisel3.util._
import utility.Decoding

abstract class HsiaoDecoding extends AraDecoding {
  def syndrome: UInt
}

/** HPDcache/lowRISC Hsiao matrices plus a balanced 16-bit extension, using source flag semantics. */
class HsiaoSecdedCode(bits: Option[Int] = None) extends AraCode("hsiao", bits) {
  override def supportedDataBits: Seq[Int] = Seq(16, 29, 32, 48, 64)
  def canDetect = true
  def canCorrect = true
  protected def checkBits(k: Int): Int = HsiaoMatrices.rows(k).size
  private def rows(k: Int): Seq[BigInt] = HsiaoMatrices.rows(k)
  private def columns(k: Int): Seq[BigInt] = (0 until k).map { i =>
    rows(k).zipWithIndex.foldLeft(BigInt(0)) { case (column, (row, j)) =>
      if (row.testBit(i)) column.setBit(j) else column
    }
  }
  def encode(x: UInt, poison: Bool = false.B): UInt = {
    val r = width(x.getWidth) - x.getWidth
    // Two check-column flips give a nonzero even-weight syndrome and leave payload intact.
    Cat(LinearEcc.parityRows(x, rows(x.getWidth)) ^ Mux(poison, 3.U(r.W), 0.U(r.W)), x)
  }

  private class Correction(data: UInt, syndrome: UInt) extends Decoding {
    val uncorrected = data
    private val dataHits = VecInit(columns(data.getWidth).map(c => syndrome === c.U(syndrome.getWidth.W))).asUInt
    val corrected = data ^ dataHits
    // Every payload column has odd weight, so a hit already excludes UE.
    override def usableCorrectionMask = dataHits
    // Preserve err_o[0]/err_o[1] even for syndromes beyond the SECDED guarantee.
    val correctable = syndrome.xorR
    val uncorrectable = !correctable && syndrome.orR
  }

  override def decode(y: UInt): HsiaoDecoding = new HsiaoDecoding {
    private val k = payloadBits(y)
    private val r = checkBits(k)
    private val received = y(k+r-1, k)
    val uncorrected = y(k-1, 0)
    val ecc = LinearEcc.parityRows(uncorrected, rows(k))
    val syndrome = LinearEcc.syndrome(y, k, rows(k))
    private val correction = new Correction(uncorrected, syndrome)
    private val checkHits = VecInit((0 until r).map(j => syndrome === (BigInt(1) << j).U(r.W))).asUInt
    val corrected = correction.corrected
    override def usableCorrectionMask = correction.usableCorrectionMask
    // The source supplies only corrected payload; expose corrected check bits for the Code adapter too.
    val correctedEcc = received ^ checkHits
    val correctable = correction.correctable
    val uncorrectable = correction.uncorrectable
    val single = correctable
    val double = false.B
    val adjacentDouble = false.B
  }

  private[ecc] def decodeChecks(word: UInt, k: Int): UInt =
    LinearEcc.syndrome(word, k, rows(k))

  private[ecc] def decodeChecked(data: UInt, syndrome: UInt): Decoding =
    new Correction(data, syndrome)
}

object HsiaoSecdedCode {
  def isName(name: String): Boolean = name == "hsiao" || name.startsWith("hsiao_")
  def fromString(name: String): HsiaoSecdedCode = name match {
    case "hsiao" => new HsiaoSecdedCode
    case "hsiao_16" => new HsiaoSecded16
    case "hsiao_29" => new HsiaoSecded29
    case "hsiao_32" => new HsiaoSecded32
    case "hsiao_48" => new HsiaoSecded48
    case "hsiao_64" => new HsiaoSecded64
    case _ => throw new IllegalArgumentException(s"Unsupported Hsiao ECC: $name (payloads: 16, 29, 32, 48, 64)")
  }
}
