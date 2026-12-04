package utility.ecc

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import utility.Code

/** Batch the generic-code widths into one module per family to keep simulation builds small. */
class BuiltinCodecBatch(name: String, widths: Seq[Int]) extends Module {
  override def desiredName = "BuiltinCodecBatch"
  private val code = Code.fromString(name)
  private val maxK = widths.max
  private val maxN = widths.map(code.width).max
  val io = IO(new Bundle {
    val data = Input(UInt(maxK.W))
    val received = Input(UInt(maxN.W))
    val poison = Input(Bool())
    val encoded = Output(Vec(widths.size, UInt(maxN.W)))
    val raw = Output(Vec(widths.size, UInt(maxK.W)))
    val corrected = Output(Vec(widths.size, UInt(maxK.W)))
    val ce = Output(Vec(widths.size, Bool()))
    val ue = Output(Vec(widths.size, Bool()))
    val error = Output(Vec(widths.size, Bool()))
    val poisoned = Output(Vec(widths.size, UInt(maxN.W)))
    val poisonUe = Output(Vec(widths.size, Bool()))
  })
  widths.zipWithIndex.foreach { case (k, i) =>
    val decoded = code.decode(io.received(code.width(k)-1, 0))
    io.encoded(i) := code.encode(io.data(k-1, 0))
    io.raw(i) := decoded.uncorrected
    io.corrected(i) := decoded.corrected
    io.ce(i) := decoded.correctable
    io.ue(i) := decoded.uncorrectable
    io.error(i) := decoded.error
    val poisoned = code.encode(io.data(k-1, 0), if (name == "none") false.B else io.poison)
    io.poisoned(i) := poisoned
    io.poisonUe(i) := code.decode(poisoned).uncorrectable
  }
}

object EmitBuiltinEcc {
  def main(args: Array[String]): Unit = {
    val widths = Seq(8, 16, 30, 31, 32, 33, 34, 36, 64, 68, 128, 256, 512)
    for (name <- Seq("none", "parity", "sec", "secded")) {
      ChiselStage.emitSystemVerilogFile(new BuiltinCodecBatch(name, widths),
        Array("--target-dir", s"${args(0)}/$name"), Array("-disable-all-randomization"))
      println(s"Emitted built-in $name at ${widths.mkString(",")}")
    }
  }
}
