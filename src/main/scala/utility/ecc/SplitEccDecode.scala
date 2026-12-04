package utility.ecc

import chisel3._
import chisel3.util._
import utility.{Code, Decoding, ParityCode, SECCode, SECDEDCode}

/** Register this bundle between check generation and error location/correction.
  * All supported codecs are systematic and linear: y XOR encode(payload) has
  * zero payload and exactly the same syndrome as y. Decoding that residual
  * therefore produces the correction mask, including the original flag semantics.
  */
class EccDecodeState(k: Int, r: Int) extends Bundle {
  val data = UInt(k.W)
  val residual = UInt(r.W)
}

object SplitEccDecode {
  private def residual(code: Code, word: UInt, k: Int): UInt = {
    val r = code.width(k) - k
    if (r == 0) 0.U(0.W) else word(k + r - 1, k) ^ code.encode(word(k - 1, 0))(k + r - 1, k)
  }

  def prepare(code: Code, word: UInt, k: Int): EccDecodeState = {
    require(code.supportsSplitEncoding, "Split decoding requires systematic linear checks")
    require(word.getWidth == code.width(k))
    val r = code.width(k) - k
    val state = Wire(new EccDecodeState(k, r))
    state.data := word(k - 1, 0)
    state.residual := residual(code, word, k)
    state
  }

  def finish(code: Code, state: EccDecodeState): Decoding =
    finishResidual(code, state.data, state.residual)

  private def finishResidual(code: Code, data: UInt, checks: UInt): Decoding = {
    val residualWord = if (checks.getWidth == 0) 0.U(data.getWidth.W)
      else Cat(checks, 0.U(data.getWidth.W))
    val decoded = code.decode(residualWord)
    new Decoding {
      val uncorrected = data
      val corrected = data ^ decoded.corrected
      override def usableCorrectionMask = decoded.usableCorrectionMask
      val correctable = decoded.correctable
      val uncorrectable = decoded.uncorrectable
    }
  }

  private def check(code: Code, word: UInt, k: Int): UInt = code match {
    case bch: AraDectedBchCode => bch.decodeChecks(word, k)
    case _: SECDEDCode | _: AraSecdedCode =>
      Cat(word.xorR, LinearEcc.syndrome(word, k, LinearEcc.hammingRows(k, word.getWidth - k - 1)))
    case hsiao: HsiaoSecdedCode => hsiao.decodeChecks(word, k)
    case daec: AraSecdedDaecCode => daec.decodeChecks(word, k)
    case sec: SECCode => LinearEcc.syndrome(word, k, sec.rows(k, word.getWidth))
    case _: ParityCode | _: AraParityCode => word.xorR.asUInt
    case _ => residual(code, word, k)
  }

  private def finishCheck(code: Code, data: UInt, checks: UInt): Decoding = code match {
    case bch: AraDectedBchCode => bch.decodeChecked(data, checks)
    case secded: SECDEDCode => secded.decodeSyndrome(data, checks(checks.getWidth - 2, 0), checks(checks.getWidth - 1))
    case secded: AraSecdedCode => secded.decodeSyndrome(data, checks(checks.getWidth - 2, 0), checks(checks.getWidth - 1))
    case hsiao: HsiaoSecdedCode => hsiao.decodeChecked(data, checks)
    case daec: AraSecdedDaecCode => daec.decodeChecked(data, checks)
    case sec: SECCode => sec.decodeSyndrome(data, checks)
    case _ => finishResidual(code, data, checks)
  }

  /** Check contribution of an XOR mask applied only to the payload bits. */
  def dataErrorCheck(code: Code, mask: UInt): UInt = {
    val k = mask.getWidth
    val r = code.width(k) - k
    require(code.supportsSplitEncoding, "Split decoding requires systematic linear checks")
    if (r == 0) 0.U(0.W) else check(code, Cat(0.U(r.W), mask), k)
  }

  def registered(code: Code, word: UInt, k: Int, enable: Bool): Decoding = {
    require(code.supportsSplitEncoding && word.getWidth == code.width(k))
    finishCheck(code, RegEnable(word(k - 1, 0), enable), RegEnable(check(code, word, k), enable))
  }

  /** Capture the faulted payload and combine the SRAM and fault checks at the same edge.
    * All check functions are linear, so checking the faulted word gives the same result.
    */
  def registeredWithCheckDelta(code: Code, word: UInt, data: UInt, checkDelta: UInt, enable: Bool): Decoding = {
    val k = data.getWidth
    require(code.supportsSplitEncoding && word.getWidth == code.width(k))
    val checks = check(code, word, k)
    require(checks.getWidth == checkDelta.getWidth)
    val combined = if (checks.getWidth == 0) checks else checks ^ checkDelta
    finishCheck(code, RegEnable(data, enable), RegEnable(combined, enable))
  }
}
