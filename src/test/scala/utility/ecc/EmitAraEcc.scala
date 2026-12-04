package utility.ecc

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage

/** Small standalone native-Chisel codec, used for source-RTL equivalence (no CPU or cache fixtures). */
class AraCodecModule(name: String, k: Int) extends Module {
  override def desiredName: String = "AraCodec"
  private val code = AraCode.fromString(name)
  private val r = code.width(k) - k
  val io = IO(new Bundle {
    val data = Input(UInt(k.W))
    val ecc = Input(UInt(r.W))
    val poison = Input(Bool())
    val encoded = Output(UInt(r.W))
    val poisoned = Output(UInt((k + r).W))
    val poisonUe = Output(Bool())
    val poisonData = Output(UInt(k.W))
    val dataOut = Output(UInt(k.W))
    val eccOut = Output(UInt(r.W))
    val error = Output(Bool())
    val corrected = Output(Bool())
    val single = Output(Bool())
    val double = Output(Bool())
    val adjacent = Output(Bool())
    val ue = Output(Bool())
  })
  val decoded = code.decode(Cat(io.ecc, io.data))
  io.encoded := code.encode(io.data)(k + r - 1, k)
  io.poisoned := code.encode(io.data, io.poison)
  val poisonResult = code.decode(io.poisoned)
  io.poisonUe := poisonResult.uncorrectable
  io.poisonData := poisonResult.corrected
  io.dataOut := decoded.corrected
  io.eccOut := decoded.correctedEcc
  io.error := decoded.error
  io.corrected := decoded.correctable
  io.single := decoded.single
  io.double := decoded.double
  io.adjacent := decoded.adjacentDouble
  io.ue := decoded.uncorrectable
}

object EmitAraEcc {
  def main(args: Array[String]): Unit = {
    require(args.length >= 1, "EmitAraEcc <target-dir> [selector ...]")
    val names = if (args.length > 1) args.drop(1).toSeq else
      AraCode.families.flatMap(f => AraCode.fromString(f).supportedDataBits.map(k => s"${f}_$k"))
    names.foreach { name =>
      val k = name.split("_").last.toInt
      ChiselStage.emitSystemVerilogFile(new AraCodecModule(name, k),
        Array("--target-dir", s"${args(0)}/$name"), Array("-disable-all-randomization"))
      println(s"Emitted $name")
    }
  }
}
