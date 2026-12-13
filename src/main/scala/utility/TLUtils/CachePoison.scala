package utility

import chisel3._
import chisel3.util._
import freechips.rocketchip.util._
import org.chipsalliance.cde.config.{Field, Parameters}

case object CachePoisonWidthKey extends Field[Int](0)

case object CachePoisonKey extends ControlKey[UInt]("cachePoison")

case class CachePoisonField(width: Int)
  extends BundleField[UInt](CachePoisonKey, Output(UInt(width.W)), _ := 0.U)

/** Bit 0 describes the lowest-addressed granule. A transfer repeats the line mask on every beat. */
object CachePoison {
  val LineBytes = 64
  val WordBytes = 8
  val Words = LineBytes / WordBytes

  def field(implicit p: Parameters): Option[UInt] = {
    val width = p(CachePoisonWidthKey)
    require(width == 0 || width == 1 || width == Words)
    Option.when(width != 0)(UInt(width.W))
  }

  def linkFields(width: Int): Seq[CachePoisonField] =
    Option.when(width != 0)(CachePoisonField(width)).toSeq

  def linkKeys(width: Int): Seq[BundleKeyBase] =
    Option.when(width != 0)(CachePoisonKey).toSeq

  def fromWords(words: UInt, width: Int): UInt = {
    require(words.getWidth == Words)
    require(width == 1 || width == Words)
    if (width == 1) words.orR.asUInt else words
  }

  def toWords(mask: UInt): UInt = {
    require(mask.getWidth == 1 || mask.getWidth == Words)
    if (mask.getWidth == 1) Fill(Words, mask(0)) else mask
  }

  def fromSlices(failed: Seq[Bool], width: Int): UInt = {
    require(failed.nonEmpty && Words % failed.size == 0)
    fromWords(VecInit(failed.flatMap(bit => Seq.fill(Words / failed.size)(bit))).asUInt, width)
  }

  // A legacy corruption flag without location means every granule may be affected.
  def normalize(mask: UInt, corrupt: Bool): UInt =
    Mux(corrupt && !mask.orR, Fill(mask.getWidth, true.B), mask)

  def fromLink(mask: Option[UInt], corrupt: Bool, width: Int): UInt =
    normalize(mask.getOrElse(0.U(width.W)), corrupt)

  def clear(mask: UInt, writeBytes: UInt): UInt = {
    require(writeBytes.getWidth == LineBytes)
    val granuleBytes = LineBytes / mask.getWidth
    val replaced = VecInit.tabulate(mask.getWidth) { i =>
      writeBytes((i + 1) * granuleBytes - 1, i * granuleBytes).andR
    }.asUInt
    mask & ~replaced
  }

  /** Byte enables are relative to the aligned payload window containing address. */
  def overlaps(mask: UInt, address: UInt, byteEnables: UInt): Bool = {
    val bytes = byteEnables.getWidth
    require(isPow2(bytes) && bytes <= LineBytes)
    val badBytes = FillInterleaved(WordBytes, toWords(mask))
    val windows = VecInit.tabulate(LineBytes / bytes)(i => badBytes((i + 1) * bytes - 1, i * bytes))
    val selected = if (bytes == LineBytes) windows(0) else windows(address(5, log2Ceil(bytes)))
    (selected & byteEnables).orR
  }
}
