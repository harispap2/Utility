// Hardcoded from best_complete_hmatrices/H_k256_r15_n271.txt; regenerate with import_daec_hmatrices.py.
package utility.ecc

/** 256 data + 15 check bits. H columns: check bits first, then data bits; do not reorder. */
class AraSecdedDaec256 extends AraSecdedDaecCode(Some(256))

object AraSecdedDaec256 {
  // Complete H row masks: bit c represents column c, including the identity check columns.
  private[ecc] val hRows: IndexedSeq[BigInt] = IndexedSeq(
    BigInt("605407752f96592829213e331898b36abc2b9e67766395e6138d35b580a458928001", 16),
    BigInt("6cd4a257b9a89a72b2911f7236ac4308a526cda4d919e2b0454a4803e4d248090002", 16),
    BigInt("64f01bb9f387f88f26dd9a8710a9b8234ef77d45d0f1ecbbfce8b1531e517e218004", 16),
    BigInt("17cef405fd09b399a07c33fa48eefb64888758f394b47249ecde21bc7107884c8008", 16),
    BigInt("672fa39fcae65fd1b79f5d98f15b8ca0133f5c25b72a1853a71c77f676b871070010", 16),
    BigInt("617de975bb465b4c873e043d611178a4c6b80b0054cd26711a90c944840440c10020", 16),
    BigInt("5721c85982cc969e95a332d26bf714f8a7376b47fb36e4c7140f1313510019208040", 16),
    BigInt("5176792fc10d01cbe10afb26d6af7106a106c45324ab31de11352de4be0eb0d20080", 16),
    BigInt("3ecb5da357c13a889525d9a065cc7b4c276cb45a40303261a40c81a842438a288100", 16),
    BigInt("2b6323885a9520f83864f9f7d1a8cded969da1134c84127bb899586614ba81700200", 16),
    BigInt("3eeab7e8dc0161beb9e8ce5ad76af134a64fb85a9cd578b4e82b5e1cbcc7c260400", 16),
    BigInt("5d832097dd0e1c36461a10c609b723a3f1cd3c595c5f6c4ec8e77b2493a7934c0800", 16),
    BigInt("e4335025ee8e60dfe71e0c5bd79cb8fb7264a515b3d1b71a1b42584330312941000", 16),
    BigInt("512c9bf48711653da759d0e9ea5402183b12ce8732484087032025e212e935122000", 16),
    BigInt("14ee15c9d14d7716ff0b6bcae3162ea6755827f8b8e9bd4939dc858ec61542894000", 16)
  )
  require(hRows.size == 15 && hRows.zipWithIndex.forall { case (row, j) =>
    row.bitLength <= 271 && (row & ((BigInt(1) << 15) - 1)) == (BigInt(1) << j)
  })
  private[ecc] val dataRows: IndexedSeq[BigInt] = hRows.map(_ >> 15)
}
