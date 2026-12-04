package utility.ecc

import chisel3._

private[utility] object LinearEcc {
  def parityRows(data: UInt, rows: Seq[BigInt]): UInt =
    VecInit(rows.map(mask => (data & mask.U(data.getWidth.W)).xorR)).asUInt

  def rowsFromColumns(columns: Seq[BigInt], checkBits: Int): Seq[BigInt] =
    (0 until checkBits).map(j => columns.zipWithIndex.foldLeft(BigInt(0)) { case (mask, (column, i)) =>
      if (column.testBit(j)) mask.setBit(i) else mask
    })

  def hammingPositions(dataBits: Int): Seq[Int] =
    Iterator.from(1).filterNot(i => (i & (i - 1)) == 0).take(dataBits).toVector

  def hammingRows(dataBits: Int, checkBits: Int): Seq[BigInt] =
    rowsFromColumns(hammingPositions(dataBits).map(BigInt(_)), checkBits)

  def syndrome(word: UInt, dataBits: Int, rows: Seq[BigInt]): UInt =
    parityRows(word, rows.zipWithIndex.map { case (row, i) => row.setBit(dataBits + i) })

  // XORing the payload parity and the check parities is one linear
  // projection of the payload. Compute it alongside the other check bits.
  def overallCheck(data: UInt, rows: Seq[BigInt]): Bool = {
    val allData = (BigInt(1) << data.getWidth) - 1
    val mask = rows.foldLeft(allData)(_ ^ _)
    (data & mask.U(data.getWidth.W)).xorR
  }
}
