package utility.ecc

import org.scalatest.flatspec.AnyFlatSpec
import utility.{Code, ParityCode, SECDEDCode}

class AraCodeSelectionTest extends AnyFlatSpec {
  behavior of "Ara ECC selection"
  it should "preserve existing implementations and select each source width explicitly" in {
    assert(Code.fromString("parity").isInstanceOf[ParityCode])
    assert(Code.fromString("secded").isInstanceOf[SECDEDCode])
    assert(Code.fromString("ara_parity_16").isInstanceOf[AraParity16])
    assert(Code.fromString("ara_secded_16").isInstanceOf[AraSecded16])
    assert(Code.fromString("ara_parity").width(16) == 17)
    assert(Code.fromString("ara_secded").width(16) == 22)
    for ((k, n) <- Seq(36 -> 43, 68 -> 76)) {
      assert(Code.fromString("ara_secded").width(k) == n)
      val fixed = Code.fromString(s"ara_secded_$k")
      assert(fixed.isInstanceOf[AraSecdedCode] && fixed.width(k) == n)
      intercept[IllegalArgumentException](fixed.width(64))
    }
    intercept[IllegalArgumentException](Code.fromString("ara_parity_36"))
    assert(!Code.fromString("ara_parity_16").canCorrect)
    assert(Code.fromString("ara_secded_16").canCorrect)
    for ((family, widths) <- Seq(
      "ara_parity" -> Seq(1, 1, 1, 1), "ara_secded" -> Seq(8, 9, 10, 11),
      "ara_dected_bch" -> Seq(15, 17, 19, 21))) {
      for ((k, r) <- Seq(64, 128, 256, 512).zip(widths)) {
        assert(Code.fromString(family).width(k) == k + r)
        assert(Code.fromString(s"${family}_$k").width(k) == k + r)
      }
    }
    assert(Code.fromString("ara_secded_daec_64").width(64) == 75)
    assert(Code.fromString("ara_dected_bch_16").isInstanceOf[AraDectedBch16])
    assert(Code.fromString("ara_dected_bch_16").width(16) == 27)
    assert(Code.fromString("ara_dected_bch").width(16) == 27)
    assert(Code.fromString("ara_secded_daec_512").width(512) == 529)
    for ((k, r) <- Seq(16 -> 8, 128 -> 13, 256 -> 15)) {
      assert(Code.fromString(s"ara_secded_daec_$k").width(k) == k + r)
      assert(Code.fromString("ara_secded_daec").width(k) == k + r)
    }
    assert(Code.fromString("ara_secded_daec_16").isInstanceOf[AraSecdedDaec16])
    assert(Code.fromString("ara_secded_daec_128").isInstanceOf[AraSecdedDaec128])
    assert(Code.fromString("ara_secded_daec_256").isInstanceOf[AraSecdedDaec256])
    intercept[IllegalArgumentException](Code.fromString("ara_secded_64").width(128))
    intercept[IllegalArgumentException](Code.fromString("ara_dected_bch_16").width(64))
    intercept[IllegalArgumentException](Code.fromString("ara_parity_16").width(64))
    intercept[IllegalArgumentException](Code.fromString("ara_secded_16").width(64))
    intercept[IllegalArgumentException](Code.fromString("ara_parity").width(32))
    intercept[IllegalArgumentException](Code.fromString("ara_secded").width(32))
    intercept[IllegalArgumentException](Code.fromString("ara_secded_daec_128").width(256))
    intercept[IllegalArgumentException](Code.fromString("ara_secded_123"))
    intercept[IllegalArgumentException](Code.fromString("ara_unknown"))
  }
}
