/***************************************************************************************
* Copyright (c) 2020-2021 Institute of Computing Technology, Chinese Academy of Sciences
* Copyright (c) 2020-2021 Peng Cheng Laboratory
*
* XiangShan is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/

// See LICENSE.Berkeley for license details.

package utility

import chisel3._
import chisel3.util._
import chisel3.util.random.LFSR
import utility.ecc.LinearEcc

abstract class Decoding
{
  def uncorrected: UInt
  def corrected: UInt
  def correctable: Bool
  def uncorrectable: Bool // If true, correctable should be ignored
  def error = correctable || uncorrectable

  // Cache consumers apply a validated bit mask in one XOR. Keep the
  // historical corrected output and flags available to other callers.
  def usableCorrectionMask: UInt = Mux(uncorrectable, 0.U, uncorrected ^ corrected)
  final def correctedForUse: UInt = uncorrected ^ usableCorrectionMask
  final def correctedWhen(enable: Bool): UInt = uncorrected ^ Mux(enable, usableCorrectionMask, 0.U)

  // Return the check bits that go with the corrected payload. Hamming
  // decoders can restore them directly from the syndrome.
  def restoredChecks(received: UInt, enable: Bool, encode: UInt => UInt): UInt =
    Mux(enable && correctable && !uncorrectable, encode(correctedForUse), received)
}

abstract class Code
{
  def canDetect: Boolean
  def canCorrect: Boolean

  /** Non-poisoned check bits are linear, above an unchanged systematic payload. */
  def supportsSplitEncoding: Boolean = false

  def width(w0: Int): Int

  /** Encode x to a codeword suitable for decode.
   *  If poison is true, the decoded value will report uncorrectable
   *  error despite uncorrected == corrected == x.
   */
  def encode(x: UInt, poison: Bool = false.B): UInt
  def decode(x: UInt): Decoding

  /** Copy the bits in x to the right bit positions in an encoded word,
   *  so that x === decode(swizzle(x)).uncorrected; but don't generate
   *  the other code bits, so decode(swizzle(x)).error might be true.
   *  For codes for which this operation is not trivial, throw an
   *  UnsupportedOperationException.  */
  def swizzle(x: UInt): UInt
}

class IdentityCode extends Code
{
  override def supportsSplitEncoding = true
  def canDetect = false
  def canCorrect = false

  def width(w0: Int) = w0
  def encode(x: UInt, poison: Bool = false.B) = {
    require (poison.isLit && poison.litValue == 0, "IdentityCode can not be poisoned")
    x
  }
  def swizzle(x: UInt) = x
  def decode(y: UInt) = new Decoding {
    def uncorrected = y
    def corrected = y
    override def usableCorrectionMask = 0.U(y.getWidth.W)
    def correctable = false.B
    def uncorrectable = false.B
  }
}

class ParityCode extends Code
{
  override def supportsSplitEncoding = true
  def canDetect = true
  def canCorrect = false

  def width(w0: Int) = w0+1
  def encode(x: UInt, poison: Bool = false.B) = Cat(x.xorR ^ poison, x)
  def swizzle(x: UInt) = Cat(false.B, x)
  def decode(y: UInt) = new Decoding {
    val uncorrected = y(y.getWidth-2,0)
    val corrected = uncorrected
    override def usableCorrectionMask = 0.U(uncorrected.getWidth.W)
    val correctable = false.B
    val uncorrectable = y.xorR
  }
}

class SECCode extends Code
{
  override def supportsSplitEncoding = true
  def canDetect = true
  def canCorrect = true

  // SEC codes may or may not be poisonous depending on the length
  // If the code is perfect, every non-codeword is correctable
  def poisonous(n: Int) = !isPow2(n+1)

  def width(k: Int) = {
    val m = log2Floor(k) + 1
    k + m + (if((1 << m) < m+k+1) 1 else 0)
  }
  def swizzle(x: UInt) = {
    val k = x.getWidth
    val n = width(k)
    Cat(0.U((n-k).W), x)
  }

  // An (n=16, k=11) Hamming code is naturally encoded as:
  //   PPxPxxxPxxxxxxxP where P are parity bits and x are data
  //   Indexes typically start at 1, because then the P are on powers of two
  // In systematic coding, you put all the data in the front:
  //   xxxxxxxxxxxPPPPP
  //   Indexes typically start at 0, because Computer Science
  // For sanity when reading SRAMs, you want systematic form.

  private[utility] def rows(k: Int, n: Int): Seq[BigInt] = {
    require(n >= 3 && k >= 1 && !isPow2(n))
    LinearEcc.hammingRows(k, n - k)
  }

  private[utility] def dataFlipMask(k: Int, syndrome: UInt): UInt =
    VecInit(LinearEcc.hammingPositions(k).map(position => syndrome === position.U)).asUInt

  private[utility] def correct(data: UInt, syndrome: UInt): UInt = {
    val hits = LinearEcc.hammingPositions(data.getWidth).map(position => syndrome === position.U)
    data ^ VecInit(hits).asUInt
  }

  private[utility] def decodeSyndrome(data: UInt, syndrome: UInt): Decoding = new Decoding {
    private val n = data.getWidth + syndrome.getWidth
    val uncorrected = data
    override val usableCorrectionMask = dataFlipMask(data.getWidth, syndrome)
    val corrected = data ^ usableCorrectionMask
    val correctable = syndrome.orR
    val uncorrectable = if (poisonous(n)) { syndrome > n.U } else { false.B }
    override def restoredChecks(received: UInt, enable: Bool, encode: UInt => UInt): UInt =
      received ^ Mux(enable && PopCount(syndrome) === 1.U, syndrome, 0.U)
  }

  def encode(x: UInt, poison: Bool = false.B) = {
    val k = x.getWidth
    val n = width(k)
    require ((poison.isLit && poison.litValue == 0) || poisonous(n), s"SEC code of length ${n} cannot be poisoned")

    /* By setting the entire syndrome on poison, the corrected bit falls off the end of the code */
    val checks = LinearEcc.parityRows(x, rows(k, n)) ^ Fill(n - k, poison)
    Cat(checks, x)
  }

  def decode(y: UInt): Decoding = {
    val n = y.getWidth
    val k = n - log2Ceil(n)
    decodeSyndrome(y(k - 1, 0), LinearEcc.syndrome(y, k, rows(k, n)))
  }
}

class SECDEDCode extends Code
{
  override def supportsSplitEncoding = true
  def canDetect = true
  def canCorrect = true

  private val sec = new SECCode
  def width(k: Int) = sec.width(k)+1
  def encode(x: UInt, poison: Bool = false.B) = {
    // toggling two bits ensures the error is uncorrectable
    // to ensure corrected == uncorrected, we pick one redundant
    // bit from SEC (the highest); correcting it does not affect
    // corrected == uncorrected. the second toggled bit is the
    // parity bit, which also does not appear in the decoding
    val k = x.getWidth
    val n = sec.width(k)
    val rows = sec.rows(k, n)
    val toggle = Cat(poison, poison) << (n - 1)
    Cat(LinearEcc.overallCheck(x, rows), LinearEcc.parityRows(x, rows), x) ^ toggle
  }
  def swizzle(x: UInt) = Cat(false.B, sec.swizzle(x))

  private[utility] def decodeSyndrome(data: UInt, syndrome: UInt, odd: Bool): Decoding = new Decoding {
    val uncorrected = data
    val corrected = sec.correct(data, syndrome)
    val correctable = odd
    val uncorrectable = !odd && syndrome.orR
  }

  def decode(word: UInt): Decoding = {
    val n = word.getWidth - 1
    val k = n - log2Ceil(n)
    decodeSyndrome(word(k - 1, 0), LinearEcc.syndrome(word, k, sec.rows(k, n)), word.xorR)
  }
}

object ErrGen
{
  // generate a 1-bit error with approximate probability 2^-f
  def apply(width: Int, f: Int): UInt = {
    require(width > 0 && f >= 0 && log2Up(width) + f <= 16)
    UIntToOH(LFSR(16)(log2Up(width)+f-1,0))(width-1,0)
  }
  def apply(x: UInt, f: Int): UInt = x ^ apply(x.getWidth, f)
}

trait CanHaveErrors extends Bundle {
  val correctable: Option[ValidIO[UInt]]
  val uncorrectable: Option[ValidIO[UInt]]
}

case class ECCParams(
  bytes: Int = 1,
  code: Code = new IdentityCode,
  notifyErrors: Boolean = false
)

object Code {
  def fromString(s: Option[String]): Code = fromString(s.getOrElse("none"))
  def fromString(s: String): Code = s.toLowerCase match {
    case "none" => new IdentityCode
    case "identity" => new IdentityCode
    case "parity" => new ParityCode
    case "sec" => new SECCode
    case "secded" => new SECDEDCode
    case name if ecc.HsiaoSecdedCode.isName(name) => ecc.HsiaoSecdedCode.fromString(name)
    case name if ecc.AraCode.isName(name) => ecc.AraCode.fromString(name)
    case _ => throw new IllegalArgumentException("Unknown ECC type")
  }
}
