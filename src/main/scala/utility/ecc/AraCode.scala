// Native Chisel ports of CAL/ara/rtl/ecc. Existing utility codes are intentionally unchanged.
package utility.ecc

import chisel3._
import chisel3.util._
import utility.{Code, Decoding}

/** The original RTL's additional decoder outputs, alongside the cache's Code interface. */
abstract class AraDecoding extends Decoding {
  def ecc: UInt
  def correctedEcc: UInt
  def single: Bool
  def double: Bool
  def adjacentDouble: Bool
}

abstract class AraCode(val family: String, val fixedDataBits: Option[Int]) extends Code {
  override def supportsSplitEncoding = true
  def supportedDataBits: Seq[Int] = Seq(64, 128, 256, 512)
  protected def checkBits(k: Int): Int
  protected def validate(k: Int): Unit = {
    require(supportedDataBits.contains(k), s"$family supports ${supportedDataBits.mkString(", ")} data bits, not $k")
    require(fixedDataBits.forall(_ == k), s"$family selected ${fixedDataBits.getOrElse(k)} data bits, received $k")
  }
  final def width(k: Int): Int = { validate(k); k + checkBits(k) }
  protected final def payloadBits(y: UInt): Int = {
    val k = supportedDataBits.find(k => k + checkBits(k) == y.getWidth)
      .getOrElse(throw new IllegalArgumentException(s"$family: invalid codeword width ${y.getWidth}"))
    validate(k)
    k
  }
  final def swizzle(x: UInt): UInt = Cat(0.U((width(x.getWidth) - x.getWidth).W), x)
  override def decode(y: UInt): AraDecoding
}

object AraCode {
  val families: Seq[String] = Seq("ara_parity", "ara_secded", "ara_dected_bch", "ara_secded_daec")
  def isName(name: String): Boolean = families.exists(f => name == f || name.startsWith(f + "_"))
  def fromString(name: String): AraCode = {
    val concrete: Option[AraCode] = name match {
      case "ara_parity_16" => Some(new AraParity16)
      case "ara_parity_64" => Some(new AraParity64)
      case "ara_parity_128" => Some(new AraParity128)
      case "ara_parity_256" => Some(new AraParity256)
      case "ara_parity_512" => Some(new AraParity512)
      case "ara_secded_16" => Some(new AraSecded16)
      case "ara_secded_64" => Some(new AraSecded64)
      case "ara_secded_128" => Some(new AraSecded128)
      case "ara_secded_256" => Some(new AraSecded256)
      case "ara_secded_512" => Some(new AraSecded512)
      case "ara_dected_bch_16" => Some(new AraDectedBch16)
      case "ara_dected_bch_64" => Some(new AraDectedBch64)
      case "ara_dected_bch_128" => Some(new AraDectedBch128)
      case "ara_dected_bch_256" => Some(new AraDectedBch256)
      case "ara_dected_bch_512" => Some(new AraDectedBch512)
      case "ara_secded_daec_16" => Some(new AraSecdedDaec16)
      case "ara_secded_daec_64" => Some(new AraSecdedDaec64)
      case "ara_secded_daec_128" => Some(new AraSecdedDaec128)
      case "ara_secded_daec_256" => Some(new AraSecdedDaec256)
      case "ara_secded_daec_512" => Some(new AraSecdedDaec512)
      case _ => None
    }
    if (concrete.nonEmpty) return concrete.get
    val family = families.sortBy(-_.length).find(f => name == f || name.startsWith(f + "_"))
      .getOrElse(throw new IllegalArgumentException(s"Unknown Ara ECC: $name"))
    val suffix = name.stripPrefix(family)
    val bits = if (suffix.isEmpty) None else {
      require(suffix.matches("_(16|36|64|68|128|256|512)"), s"Invalid Ara ECC granularity: $name")
      Some(suffix.drop(1).toInt)
    }
    val code: AraCode = family match {
      case "ara_parity" => new AraParityCode(bits)
      case "ara_secded" => new AraSecdedCode(bits)
      case "ara_dected_bch" => new AraDectedBchCode(bits)
      case "ara_secded_daec" => new AraSecdedDaecCode(bits)
    }
    bits.foreach(code.width)
    code
  }

}
