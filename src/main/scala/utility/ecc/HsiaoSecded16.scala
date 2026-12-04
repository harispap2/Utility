// Repository-created Hsiao(22,16) extension; the supplied HPDcache RTL has no 16-bit variant.
// Generated and distance-checked by scripts/ecc/generate_hsiao16.py.
package utility.ecc

class HsiaoSecded16 extends HsiaoSecdedCode(Some(16))

private[ecc] object HsiaoSecded16 {
  // H = [A | I6], in stored-bit order: sixteen payload bits, then six check bits.
  val rows: Seq[BigInt] = Seq(BigInt("2b1b", 16), BigInt("456d", 16), BigInt("16b6", 16), BigInt("98c7", 16), BigInt("e0f8", 16), BigInt("ff00", 16))
}
