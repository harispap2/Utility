package utility.sram

import chisel3._
import chisel3.util._
import chisel3.simulator.HasSimulator
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import scala.util.Random

class FaultableInterleavedSRAM(layout: DataBitInterleaving.Layout, mask: Boolean, name: String)
    extends DataInterleavedSRAM(UInt(layout.rowBits.W), 32, layout,
      useBitmask = mask, shouldReset = true, suffix = name) {
  val inject = IO(Input(new Bundle {
    val valid = Bool()
    val address = UInt(log2Ceil(32 / layout.rowsPerGroup).W)
    val data = UInt(layout.storageBits.W)
  }))
  val stored = IO(Output(UInt(layout.storageBits.W)))
  stored := array.io.r.resp.data.head
  when (inject.valid) {
    array.io.r.req.valid := false.B
    array.io.w.req.valid := true.B
    array.io.w.req.bits.apply(inject.data, inject.address, 1.U)
  }
}

class DataInterleavedSRAMTest extends AnyFlatSpec with ChiselSim {
  private implicit val simulator: HasSimulator = HasSimulator.simulators.verilator(
    compilationSettings = svsim.CommonCompilationSettings(
      availableParallelism = svsim.CommonCompilationSettings.AvailableParallelism.UpTo(2)),
    verilatorSettings = svsim.verilator.Backend.CompilationSettings.default.withParallelism(Some(
      svsim.verilator.Backend.CompilationSettings.Parallelism.Uniform.default.withNum(2))))

  behavior of "Independent data-bit interleaved SRAM storage"
  for (depth <- Seq(2, 4, 8); (name, width, k, offsets, masked) <- Seq(
    ("dcache", 88, 16, Seq(0, 22, 44, 66), true),
    ("icache", 73, 64, Seq(9), false),
    ("l2", 548, 128, Seq(0, 137, 274, 411), false))) {
    it should s"preserve logical reads, partial writes and physical bursts for $name depth $depth" in {
      val layout = DataBitInterleaving.Layout(width, k, offsets, depth)
      val rows = layout.rowsPerGroup
      val words = rows * offsets.size
      val full = (BigInt(1) << width) - 1
      // Independent address/column oracle, without using Layout's permutation tables.
      val positions = Array.fill(layout.storageBits)(-1)
      for (word <- 0 until words; bit <- 0 until k) {
        val physical = (word / depth) * k * depth + bit * depth + word % depth
        positions(physical) = (word / offsets.size) * width + offsets(word % offsets.size) + bit
      }
      val used = positions.filter(_ >= 0).toSet
      var next = words * k
      for (bit <- 0 until layout.storageBits if !used(bit)) { positions(next) = bit; next += 1 }
      def pack(logical: BigInt): BigInt = positions.zipWithIndex.foldLeft(BigInt(0)) {
        case (out, (source, dest)) => if (logical.testBit(source)) out.setBit(dest) else out
      }
      def unpack(physical: BigInt): BigInt = positions.zipWithIndex.foldLeft(BigInt(0)) {
        case (out, (dest, source)) => if (physical.testBit(source)) out.setBit(dest) else out
      }
      val random = new Random(0x494cL + depth + width)
      val memory = Array.fill[BigInt](32)(0)
      simulate(new FaultableInterleavedSRAM(layout, masked, s"test_${name}_$depth")) { c =>
        c.io.r.req.valid.poke(false.B); c.io.r.req.bits.setIdx.poke(0.U)
        c.io.w.req.valid.poke(false.B); c.io.w.req.bits.setIdx.poke(0.U)
        c.io.w.req.bits.data.head.poke(0.U)
        c.io.w.req.bits.bitmask.foreach(_.poke(0.U))
        c.io.w.req.bits.flattened_bitmask.foreach(_.poke(0.U))
        c.inject.valid.poke(false.B); c.inject.address.poke(0.U); c.inject.data.poke(0.U)
        c.clock.step(36)
        def waitReady(ready: Bool): Unit = {
          var cycles = 0
          while (!ready.peek().litToBoolean && cycles < 8) { c.clock.step(); cycles += 1 }
          ready.expect(true.B)
        }
        def read(address: Int): Unit = {
          waitReady(c.io.r.req.ready)
          c.io.r.req.valid.poke(true.B); c.io.r.req.bits.setIdx.poke(address.U)
          c.clock.step(); c.io.r.req.valid.poke(false.B)
          c.io.r.resp.data.head.expect(memory(address).U)
          val base = address / rows * rows
          val logical = (0 until rows).foldLeft(BigInt(0))((v, r) => v | (memory(base+r) << (r*width)))
          c.stored.expect(pack(logical).U)
        }
        def write(address: Int, value: BigInt, mask: BigInt): Unit = {
          waitReady(c.io.w.req.ready)
          c.io.w.req.valid.poke(true.B); c.io.w.req.bits.setIdx.poke(address.U)
          c.io.w.req.bits.data.head.poke(value.U)
          c.io.w.req.bits.bitmask.foreach(_.poke(mask.U))
          c.io.w.req.bits.flattened_bitmask.foreach(_.poke(mask.U))
          c.clock.step(); c.io.w.req.valid.poke(false.B)
          if (masked || rows > 1) {
            c.io.busy.expect(true.B); c.io.r.req.ready.expect(false.B); c.io.w.req.ready.expect(false.B)
          }
          memory(address) = (memory(address) & (full ^ mask)) | (value & mask)
        }
        for (address <- 0 until 32) write(address, BigInt(width, random), full)
        for (cycle <- 0 until 160) {
          val address = random.nextInt(32)
          val mask = if (!masked) full else if (cycle % 2 == 0)
            ((BigInt(1) << 22) - 1) << (22 * random.nextInt(4)) else BigInt(width, random)
          write(address, BigInt(width, random), mask)
          read(address)
          read(address ^ 1)
        }
        for (address <- 0 until 32) read(address)
        // Persist a burst in the actual encoded SRAM row, then read through the inverse wiring.
        for (sample <- 0 until 16) {
          val base = (random.nextInt(32) / rows) * rows
          read(base)
          val logical = (0 until rows).foldLeft(BigInt(0))((v, r) => v | (memory(base+r) << (r*width)))
          val length = if (sample % 2 == 0) depth else 2 * depth
          val start = random.nextInt(layout.payloadBits - length + 1)
          val burst = ((BigInt(1) << length) - 1) << start
          val received = pack(logical) ^ burst
          c.inject.address.poke((base / rows).U); c.inject.data.poke(received.U)
          c.inject.valid.poke(true.B); c.clock.step(); c.inject.valid.poke(false.B)
          val expected = unpack(received)
          val logicalFault = unpack(burst)
          for (word <- 0 until words) {
            val offset = (word / offsets.size) * width + offsets(word % offsets.size)
            assert(((logicalFault >> offset) & ((BigInt(1) << k)-1)).bitCount <= (length+depth-1)/depth)
          }
          for (r <- 0 until rows) memory(base+r) = (expected >> (r*width)) & full
          for (r <- 0 until rows) read(base+r)
        }
      }
    }
  }
}
