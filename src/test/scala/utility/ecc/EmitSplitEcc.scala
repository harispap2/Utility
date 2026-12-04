package utility.ecc

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import utility.Code

/** Same accepted-write boundary used by DCache; exposed for independent matrix tests. */
class SplitEccPipeline(name: String, k: Int) extends Module {
  private val code = Code.fromString(name)
  private val r = code.width(k) - k
  val io = IO(new Bundle {
    val data = Input(UInt(k.W))
    val enable = Input(Bool())
    val valid = Output(Bool())
    val heldData = Output(UInt(k.W))
    val checks = Output(UInt(math.max(1, r).W))
  })
  private val valid = RegInit(false.B)
  when (io.enable) { valid := true.B }
  io.valid := valid
  io.heldData := RegEnable(io.data, io.enable)
  io.checks := (if (r == 0) 0.U else SplitEcc.finish(RegEnable(SplitEcc.partials(code, io.data), io.enable)))
}

object EmitSplitEcc {
  def main(args: Array[String]): Unit = {
    val catalog = ujson.read(os.read(os.Path(args(0), os.pwd))).arr
    for (entry <- catalog) {
      val name = entry("selector").str
      val k = entry("data_bits").num.toInt
      ChiselStage.emitSystemVerilogFile(new SplitEccPipeline(name, k),
        Array("--target-dir", s"${args(1)}/${name}_k$k"), Array("-disable-all-randomization"))
      println(s"Emitted split encoder $name/$k")
    }
  }
}
