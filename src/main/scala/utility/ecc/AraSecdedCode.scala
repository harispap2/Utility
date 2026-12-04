package utility.ecc

import chisel3._
import chisel3.util._
import utility.Decoding

/** Port of ecc_secded_{64,128,256,512}.sv, extended to 16-bit data and 36/68-bit L1 tags. */
class AraSecdedCode(bits: Option[Int] = None) extends AraCode("ara_secded", bits) {
  override def supportedDataBits: Seq[Int] = Seq(16, 36, 64, 68, 128, 256, 512)
  def canDetect = true
  def canCorrect = true
  protected def checkBits(k: Int): Int = {
    var lower = 1
    while ((BigInt(1) << lower) < k + lower + 1) lower += 1
    lower + 1
  }
  def encode(x: UInt, poison: Bool = false.B): UInt = {
    val k = x.getWidth
    val r = width(k) - k
    val rows = LinearEcc.hammingRows(k, r - 1)
    val check = LinearEcc.parityRows(x, rows)
    // Flip one Hamming check and overall parity: a detected double error, payload unchanged.
    val checks = Cat(LinearEcc.overallCheck(x, rows), check)
    Cat(checks ^ Mux(poison, ((BigInt(1) << (r - 1)) | 1).U(r.W), 0.U(r.W)), x)
  }

  private class Correction(data: UInt, syndrome: UInt, odd: Bool) extends Decoding {
    private val k = data.getWidth
    // The shortened Hamming word uses every location through its last bit,
    // including the power-of-two check locations. Zero represents parity only.
    private val known = syndrome <= (k + syndrome.getWidth).U
    val uncorrected = data
    val correctable = odd && known
    val uncorrectable = syndrome.orR && (!odd || !known)
    private val hits = VecInit(LinearEcc.hammingPositions(k).map(pos => syndrome === pos.U)).asUInt
    // A hit already proves a valid location. Keep the range check off the correction path.
    override val usableCorrectionMask = Mux(odd, hits, 0.U(k.W))
    val corrected = data ^ usableCorrectionMask

    def correctedChecks(received: UInt, enable: Bool): UInt = {
      val checkHits = VecInit((0 until syndrome.getWidth).map(j => syndrome === (1 << j).U)).asUInt
      val correction = Cat(!syndrome.orR, checkHits)
      received ^ Mux(enable && odd, correction, 0.U(received.getWidth.W))
    }
  }

  def decode(y: UInt): AraDecoding = new AraDecoding {
    private val k = payloadBits(y)
    private val r = checkBits(k)
    private val rows = LinearEcc.hammingRows(k, r - 1)
    private val received = y(k + r - 1, k)
    private val correction = new Correction(y(k - 1, 0), LinearEcc.syndrome(y, k, rows), y.xorR)
    val uncorrected = correction.uncorrected
    val corrected = correction.corrected
    override def usableCorrectionMask = correction.usableCorrectionMask
    val correctable = correction.correctable
    val uncorrectable = correction.uncorrectable
    val correctedEcc = correction.correctedChecks(received, true.B)
    override def restoredChecks(received: UInt, enable: Bool, encode: UInt => UInt): UInt =
      correction.correctedChecks(received, enable)
    val ecc = Cat(LinearEcc.overallCheck(uncorrected, rows), LinearEcc.parityRows(uncorrected, rows))
    val single = correctable
    val double = false.B
    val adjacentDouble = false.B
  }

  private[ecc] def decodeSyndrome(data: UInt, syndrome: UInt, odd: Bool): Decoding =
    new Correction(data, syndrome, odd)
}
