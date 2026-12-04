package utility.ecc

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage

class HsiaoCodecModule(name: String, k: Int) extends Module {
  override def desiredName = "HsiaoCodec"
  private val code = HsiaoSecdedCode.fromString(name)
  private val n = code.width(k)
  private val r = n-k
  val io = IO(new Bundle {
    val data = Input(UInt(k.W))
    val ecc = Input(UInt(r.W))
    val poison = Input(Bool())
    val encoded = Output(UInt(n.W))
    val poisoned = Output(UInt(n.W))
    val dataOut = Output(UInt(k.W))
    val eccOut = Output(UInt(r.W))
    val syndrome = Output(UInt(r.W))
    val errors = Output(UInt(2.W))
    val poisonUe = Output(Bool())
    val poisonData = Output(UInt(k.W))
  })
  val decoded = code.decode(Cat(io.ecc, io.data))
  io.encoded := code.encode(io.data)
  io.poisoned := code.encode(io.data, io.poison)
  io.dataOut := decoded.corrected
  io.eccOut := decoded.correctedEcc
  io.syndrome := decoded.syndrome
  io.errors := Cat(decoded.uncorrectable, decoded.correctable)
  val poisoned = code.decode(io.poisoned)
  io.poisonUe := poisoned.uncorrectable
  io.poisonData := poisoned.corrected
}

object EmitHsiaoEcc {
  def main(args: Array[String]): Unit = {
    for (k <- Seq(16, 29, 32, 48, 64)) {
      ChiselStage.emitSystemVerilogFile(new HsiaoCodecModule(s"hsiao_$k", k),
        Array("--target-dir", s"${args(0)}/hsiao_$k"), Array("-disable-all-randomization"))
      println(s"Emitted hsiao_$k")
    }
  }
}
