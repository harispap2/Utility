package utility.ecc

import chisel3._
import utility.Code

/** Combinational pieces of a systematic linear encoder. Callers own registers/enables.
  * Each contribution retains the original payload width and codec's exact check-bit ordering.
  * Poison is deliberately excluded: this helper serves normal writes and read checking.
  */
object SplitEcc {
  def partials(code: Code, data: UInt, groups: Int = 4): Vec[UInt] = {
    require(code.supportsSplitEncoding, "Codec must declare systematic linear check generation")
    require(data.getWidth > 0 && groups > 0)
    val k = data.getWidth
    val r = code.width(k) - k
    val groupBits = (k + groups - 1) / groups
    VecInit((0 until groups).map { group =>
      val low = group * groupBits
      val count = math.max(0, math.min(groupBits, k - low))
      if (r == 0 || count == 0) 0.U(r.W)
      else {
        val mask = ((BigInt(1) << count) - 1) << low
        code.encode(data & mask.U(k.W))(k + r - 1, k)
      }
    })
  }

  /** Explicit balanced XOR tree; no clock or state is introduced here. */
  def finish(parts: Seq[UInt]): UInt = {
    require(parts.nonEmpty)
    if (parts.size == 1) parts.head
    else {
      val (left, right) = parts.splitAt(parts.size / 2)
      finish(left) ^ finish(right)
    }
  }
}
