package utility.sram

import chisel3._
import chisel3.util._

/** Storage layout only: ECC computation and logical word numbering are unchanged. */
object DataBitInterleaving {
  val depths: Seq[Int] = Seq(1, 2, 4, 8)

  /** Payload offsets refer to the original logical SRAM row, from bit zero upward.
    * Only payload bits are interleaved. Checks/padding occupy a separate trailing region.
    * If one row has fewer than `depth` ECC words, adjacent logical rows share a physical row.
    */
  case class Layout(rowBits: Int, dataBits: Int, payloadOffsets: Seq[Int], depth: Int) {
    require(depths.contains(depth), s"Data interleaving depth must be 1, 2, 4 or 8, got $depth")
    require(rowBits > 0 && dataBits > 0 && payloadOffsets.nonEmpty)
    private val inRow = payloadOffsets.flatMap(o => (0 until dataBits).map(_ + o))
    require(inRow.distinct.size == inRow.size && inRow.forall(b => b >= 0 && b < rowBits))
    val rowsPerGroup: Int = math.max(1, depth / payloadOffsets.size)
    require((payloadOffsets.size * rowsPerGroup) % depth == 0,
      s"${payloadOffsets.size} words/row cannot be grouped at depth $depth")
    val storageBits: Int = rowsPerGroup * rowBits
    val payloadBits: Int = rowsPerGroup * inRow.size
    private val words = (0 until rowsPerGroup).flatMap(row =>
      payloadOffsets.map(offset => (0 until dataBits).map(bit => row * rowBits + offset + bit)))
    private val payload = words.grouped(depth).flatMap(group =>
      (0 until dataBits).flatMap(bit => group.map(_(bit)))).toSeq
    private val payloadSet = payload.toSet
    val physicalToLogical: Seq[Int] = if (depth == 1) 0 until storageBits else
      payload ++ (0 until storageBits).filterNot(payloadSet)
    require(physicalToLogical.sorted == (0 until storageBits))
    private val inverse = physicalToLogical.zipWithIndex.toMap
    val logicalToPhysical: Seq[Int] = (0 until storageBits).map(inverse)

    def pack(logical: UInt): UInt = {
      require(logical.getWidth == storageBits)
      VecInit(physicalToLogical.map(logical(_))).asUInt
    }
    def unpack(physical: UInt): UInt = {
      require(physical.getWidth == storageBits)
      VecInit(logicalToPhysical.map(physical(_))).asUInt
    }
  }
}

class DataInterleavedSRAMIO[T <: Data](gen: T, set: Int, useBitmask: Boolean) extends Bundle {
  val r = Flipped(new SRAMReadBus(gen, set, 1))
  val w = Flipped(new SRAMWriteBus(gen, set, 1, useBitmask))
  val busy = Output(Bool())
  val resetDone = Output(Bool())
}

object DataInterleavedSRAM {
  case class Port[T <: Data](io: DataInterleavedSRAMIO[T])
  /** Depth one instantiates the original SRAMTemplate, preserving the disabled behavior. */
  def storage[T <: Data](gen: T, set: Int, layout: DataBitInterleaving.Layout,
    useBitmask: Boolean = false, shouldReset: Boolean = false, holdRead: Boolean = false,
    withClockGate: Boolean = false,
    hasMbist: Boolean = false, hasSramCtl: Boolean = false, suffix: String = "data_interleaved"
  )(implicit valName: sourcecode.FullName): Port[T] = {
    val port = Wire(new DataInterleavedSRAMIO(gen, set, useBitmask))
    if (layout.depth == 1) {
      val array = Module(new SRAMTemplate(gen, set, 1, singlePort = true,
        shouldReset = shouldReset, holdRead = holdRead, useBitmask = useBitmask,
        withClockGate = withClockGate, hasMbist = hasMbist, hasSramCtl = hasSramCtl,
        suffix = Some(suffix)))
      array.io.r.req.valid := port.r.req.valid
      array.io.r.req.bits := port.r.req.bits
      port.r.req.ready := array.io.r.req.ready
      port.r.resp := array.io.r.resp
      array.io.w.req.valid := port.w.req.valid
      array.io.w.req.bits := port.w.req.bits
      port.w.req.ready := array.io.w.req.ready
      port.busy := false.B
      port.resetDone := array.io.resetDone
    } else {
      require(!holdRead, "Interleaved storage exposes valid-cycle read data; hold it at the consumer if needed")
      val array = Module(new DataInterleavedSRAM(gen, set, layout, useBitmask, shouldReset,
        withClockGate, hasMbist, hasSramCtl, suffix))
      array.io.r.req.valid := port.r.req.valid
      array.io.r.req.bits := port.r.req.bits
      port.r.req.ready := array.io.r.req.ready
      port.r.resp := array.io.r.resp
      array.io.w.req.valid := port.w.req.valid
      array.io.w.req.bits := port.w.req.bits
      port.w.req.ready := array.io.w.req.ready
      port.busy := array.io.busy
      port.resetDone := array.io.resetDone
    }
    Port(port)
  }
}

/** Single-port SRAM adapter with one-cycle logical reads.
  * Whole physical rows are written, so macro mapping never needs per-bit write support.
  * Masked writes / writes to one of several grouped rows use a two-cycle read-modify-write.
  * The caller must obey ready; ECC read repair must arbitrate with this adapter's busy state.
  */
class DataInterleavedSRAM[T <: Data](
  gen: T, set: Int, layout: DataBitInterleaving.Layout,
  useBitmask: Boolean = false, shouldReset: Boolean = false,
  withClockGate: Boolean = false, hasMbist: Boolean = false, hasSramCtl: Boolean = false,
  suffix: String = "data_interleaved"
)(implicit valName: sourcecode.FullName) extends Module {
  require(layout.depth > 1 && gen.getWidth == layout.rowBits)
  require(set % layout.rowsPerGroup == 0 && set / layout.rowsPerGroup > 1)
  require(!hasMbist, "Data-bit interleaving currently requires DFX/MBIST disabled")
  private val rowBits = layout.rowBits
  private val rows = layout.rowsPerGroup
  private val rowSelectBits = log2Ceil(rows)
  private val needsRmw = useBitmask || rows > 1
  val io = IO(new DataInterleavedSRAMIO(gen, set, useBitmask))
  val array = Module(new SRAMTemplate(UInt(layout.storageBits.W), set / rows, 1,
    singlePort = true, shouldReset = shouldReset, holdRead = false,
    withClockGate = withClockGate, hasMbist = false, hasSramCtl = hasSramCtl,
    suffix = Some(s"${suffix}_il${layout.depth}")))
  private val pending = RegInit(false.B)
  private val heldData = Reg(UInt(rowBits.W))
  private val heldMask = Reg(UInt(rowBits.W))
  private val heldAddress = Reg(UInt(log2Ceil(set).W))
  def groupAddress(address: UInt): UInt = if (rows == 1) address else address >> rowSelectBits
  def rowSelect(address: UInt): UInt = if (rows == 1) 0.U else address(rowSelectBits - 1, 0)
  private val readSelect = RegEnable(rowSelect(io.r.req.bits.setIdx), io.r.req.fire)
  private val readLogical = layout.unpack(array.io.r.resp.data.head)
  io.r.resp.data.head := (if (rows == 1) readLogical else
    readLogical.asTypeOf(Vec(rows, UInt(rowBits.W)))(readSelect)).asTypeOf(gen)
  io.resetDone := array.io.resetDone
  io.busy := pending
  io.w.req.ready := !pending && array.io.resetDone
  io.r.req.ready := !pending && !io.w.req.valid && array.io.r.req.ready
  array.io.r.req.valid := false.B
  array.io.r.req.bits.apply(groupAddress(io.r.req.bits.setIdx))
  array.io.w.req.valid := false.B
  array.io.w.req.bits.apply(0.U(layout.storageBits.W), groupAddress(heldAddress), 1.U)

  when (io.r.req.fire) { array.io.r.req.valid := true.B }
  if (needsRmw) {
    when (io.w.req.fire) {
      heldData := io.w.req.bits.data.head.asUInt
      heldMask := io.w.req.bits.bitmask.getOrElse(Fill(rowBits, 1.U(1.W))) &
        Fill(rowBits, io.w.req.bits.waymask.map(_.orR).getOrElse(true.B))
      heldAddress := io.w.req.bits.setIdx
      array.io.r.req.valid := true.B
      array.io.r.req.bits.apply(groupAddress(io.w.req.bits.setIdx))
      pending := true.B
    }
    val oldRows = readLogical.asTypeOf(Vec(rows, UInt(rowBits.W)))
    val merged = VecInit((0 until rows).map { row =>
      val mask = Mux(rowSelect(heldAddress) === row.U, heldMask, 0.U(rowBits.W))
      (oldRows(row) & ~mask) | (heldData & mask)
    }).asUInt
    when (pending) {
      array.io.w.req.valid := true.B
      array.io.w.req.bits.apply(layout.pack(merged), groupAddress(heldAddress), 1.U)
      when (array.io.w.req.ready) { pending := false.B }
    }
  } else {
    array.io.w.req.valid := io.w.req.valid
    array.io.w.req.bits.apply(layout.pack(io.w.req.bits.data.head.asUInt),
      io.w.req.bits.setIdx, io.w.req.bits.waymask.getOrElse(1.U))
    io.w.req.ready := array.io.w.req.ready
  }
}
