// Hardcoded from best_complete_hmatrices/H_k128_r13_n141.txt; regenerate with import_daec_hmatrices.py.
package utility.ecc

/** 128 data + 13 check bits. H columns: check bits first, then data bits; do not reorder. */
class AraSecdedDaec128 extends AraSecdedDaecCode(Some(128))

object AraSecdedDaec128 {
  // Complete H row masks: bit c represents column c, including the identity check columns.
  private[ecc] val hRows: IndexedSeq[BigInt] = IndexedSeq(
    BigInt("1623632e618aa605e96fadfd82b215d20001", 16),
    BigInt("11ce69afcdffb92abcef29746e7a842a4002", 16),
    BigInt("12150895acb691d2e60570a6023c52a14004", 16),
    BigInt("161ef4b01edafda183418fc36798b530c008", 16),
    BigInt("1f8fece6eda271a7ec8c19c99de2c2692010", 16),
    BigInt("136088be2d9450fa4d36d9eedc8c03060020", 16),
    BigInt("e63856d50c4ea30b44262273d78a53a4040", 16),
    BigInt("168945c606d72b40ecdeb29114e262a52080", 16),
    BigInt("b3d13c3e4f29d7c2f9fffbfa84d48226100", 16),
    BigInt("1a45e22b27afd3735ddf07f0e22380400200", 16),
    BigInt("1b98d418b17785b029f495d24711fd148400", 16),
    BigInt("1cfd4ba24681b3ac1f5755c83461a5112800", 16),
    BigInt("1e01c3fa4368149d72feacd727791f01b000", 16)
  )
  require(hRows.size == 13 && hRows.zipWithIndex.forall { case (row, j) =>
    row.bitLength <= 141 && (row & ((BigInt(1) << 13) - 1)) == (BigInt(1) << j)
  })
  private[ecc] val dataRows: IndexedSeq[BigInt] = hRows.map(_ >> 13)
}
