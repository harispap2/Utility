package utility.ecc

import chisel3._
import chisel3.util._

/** Port of ecc_parity_{64,128,256,512}.sv, extended to 16 bits; independent of utility.ParityCode. */
class AraParityCode(bits: Option[Int] = None) extends AraCode("ara_parity", bits) {
  override def supportedDataBits: Seq[Int] = Seq(16, 64, 128, 256, 512)
  def canDetect = true
  def canCorrect = false
  protected def checkBits(k: Int): Int = 1
  def encode(x: UInt, poison: Bool = false.B): UInt = {
    width(x.getWidth)
    Cat(x.xorR ^ poison, x)
  }
  def decode(y: UInt): AraDecoding = new AraDecoding {
    private val k = payloadBits(y)
    val uncorrected = y(k - 1, 0)
    val corrected = uncorrected
    override def usableCorrectionMask = 0.U(k.W)
    val ecc = uncorrected.xorR.asUInt
    val correctedEcc = y(k).asUInt
    val correctable = false.B
    val uncorrectable = y.xorR
    val single = false.B
    val double = false.B
    val adjacentDouble = false.B
  }
}
