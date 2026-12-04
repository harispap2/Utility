// Hardcoded from best_complete_hmatrices/H_k16_r8_n24.txt; regenerate with import_daec_hmatrices.py.
package utility.ecc

/** 16 data + 8 check bits. H columns: check bits first, then data bits; do not reorder. */
class AraSecdedDaec16 extends AraSecdedDaecCode(Some(16))

object AraSecdedDaec16 {
  // Complete H row masks: bit c represents column c, including the identity check columns.
  private[ecc] val hRows: IndexedSeq[BigInt] = IndexedSeq(
    BigInt("66fa01", 16),
    BigInt("f65902", 16),
    BigInt("4a9504", 16),
    BigInt("b1f708", 16),
    BigInt("7d6d10", 16),
    BigInt("e3bc20", 16),
    BigInt("552840", 16),
    BigInt("5fc780", 16)
  )
  require(hRows.size == 8 && hRows.zipWithIndex.forall { case (row, j) =>
    row.bitLength <= 24 && (row & ((BigInt(1) << 8) - 1)) == (BigInt(1) << j)
  })
  private[ecc] val dataRows: IndexedSeq[BigInt] = hRows.map(_ >> 8)
}
