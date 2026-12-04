package utility.ecc

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import utility.Code
import utility.sram.DataBitInterleaving

/** One shared decoder per codec; eight stored codewords exercise depths 2/4/8. */
class InterleavedCodec(name: String, k: Int) extends Module {
  override def desiredName = "InterleavedCodec"
  private val code = Code.fromString(name)
  private val n = code.width(k)
  private val layouts = Seq(2, 4, 8).map(d => DataBitInterleaving.Layout(8*n, k,
    (0 until 8).map(_ * n), d))
  val io = IO(new Bundle {
    val logical = Input(UInt((8*n).W))
    val received = Input(UInt((8*n).W))
    val mode = Input(UInt(2.W))
    val word = Input(UInt(3.W))
    // Physical/logical bit order is unchanged; word-sized observation ports avoid
    // quadratic wide-concatenation temporaries in the native simulator.
    val stored = Output(Vec(8, UInt(n.W)))
    val restored = Output(Vec(8, UInt(n.W)))
    val data = Output(UInt(k.W))
    val ce = Output(Bool())
    val ue = Output(Bool())
  })
  val packed = layouts.map(_.pack(io.logical))
  val unpacked = layouts.map(_.unpack(io.received))
  for (word <- 0 until 8) {
    val low = word*n
    io.stored(word) := MuxLookup(io.mode, packed.head(low+n-1, low))(
      packed.zipWithIndex.map { case (bits, mode) => mode.U -> bits(low+n-1, low) })
    io.restored(word) := MuxLookup(io.mode, unpacked.head(low+n-1, low))(
      unpacked.zipWithIndex.map { case (bits, mode) => mode.U -> bits(low+n-1, low) })
  }
  val decoded = code.decode(io.restored(io.word))
  io.data := decoded.corrected
  io.ce := decoded.correctable
  io.ue := decoded.uncorrectable
}

object EmitInterleavedEcc {
  def main(args: Array[String]): Unit = {
    val catalog = ujson.read(os.read(os.Path(args(0), os.pwd))).arr
    for (entry <- catalog) {
      val name = entry("selector").str
      val k = entry("data_bits").num.toInt
      ChiselStage.emitSystemVerilogFile(new InterleavedCodec(name, k),
        Array("--target-dir", s"${args(1)}/${name}_k$k"), Array("-disable-all-randomization"))
      println(s"Emitted interleaved $name/$k")
    }
  }
}
