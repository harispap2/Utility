package utility.ecc

import chisel3._
import chisel3.util._
import utility.Code

class SplitDecoderPipeline(name: String, k: Int) extends Module {
  val code = Code.fromString(name)
  val io = IO(new Bundle {
    val word = Input(UInt(code.width(k).W))
    val enable = Input(Bool())
    val valid = Output(Bool())
    val raw = Output(UInt(k.W))
    val corrected = Output(UInt(k.W))
    val ce = Output(Bool())
    val ue = Output(Bool())
    val reference = Output(UInt(k.W))
    val referenceCe = Output(Bool())
    val referenceUe = Output(Bool())
  })
  val valid = RegInit(false.B)
  when(io.enable) { valid := true.B }
  io.valid := valid
  val staged = SplitEccDecode.registered(code, io.word, k, io.enable)
  val reference = code.decode(io.word)
  io.raw := staged.uncorrected
  io.corrected := staged.corrected
  io.ce := staged.correctable
  io.ue := staged.uncorrectable
  io.reference := reference.corrected
  io.referenceCe := reference.correctable
  io.referenceUe := reference.uncorrectable
}

object EmitSplitDecoder {
  def main(args: Array[String]): Unit = {
    for (entry <- ujson.read(os.read(os.Path(args(0), os.pwd))).arr) {
      val name = entry("selector").str
      val k = entry("data_bits").num.toInt
      _root_.circt.stage.ChiselStage.emitSystemVerilogFile(new SplitDecoderPipeline(name, k),
        Array("--target-dir", s"${args(1)}/${name}_k$k"), Array("-disable-all-randomization"))
      println(s"Emitted split decoder $name/$k")
    }
  }
}
