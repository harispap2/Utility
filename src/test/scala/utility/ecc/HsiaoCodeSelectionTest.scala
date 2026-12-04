package utility.ecc

import org.scalatest.flatspec.AnyFlatSpec
import utility.{Code, ParityCode, SECDEDCode}

class HsiaoCodeSelectionTest extends AnyFlatSpec {
  behavior of "Source Hsiao ECC selection"
  it should "select exact source widths without changing existing codecs" in {
    assert(Code.fromString("parity").isInstanceOf[ParityCode])
    assert(Code.fromString("secded").isInstanceOf[SECDEDCode])
    for ((k, r) <- Seq(16 -> 6, 29 -> 7, 32 -> 7, 48 -> 7, 64 -> 8)) {
      val code = Code.fromString(s"hsiao_$k")
      assert(code.isInstanceOf[HsiaoSecdedCode] && code.canDetect && code.canCorrect)
      assert(code.width(k) == k+r && Code.fromString("hsiao").width(k) == k+r)
      intercept[IllegalArgumentException](code.width(if (k == 64) 32 else 64))
    }
    assert(Code.fromString("hsiao_16").isInstanceOf[HsiaoSecded16])
    assert(Code.fromString("hsiao_29").isInstanceOf[HsiaoSecded29])
    assert(Code.fromString("hsiao_32").isInstanceOf[HsiaoSecded32])
    assert(Code.fromString("hsiao_48").isInstanceOf[HsiaoSecded48])
    assert(Code.fromString("hsiao_64").isInstanceOf[HsiaoSecded64])
    for (k <- Seq(34, 36, 68, 128, 256, 512)) {
      intercept[IllegalArgumentException](Code.fromString(s"hsiao_$k"))
      intercept[IllegalArgumentException](Code.fromString("hsiao").width(k))
    }
    assert(Code.fromString("ara_secded_16").isInstanceOf[AraSecded16])
  }
}
