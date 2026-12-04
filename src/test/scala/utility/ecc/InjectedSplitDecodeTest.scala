package utility.ecc

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import utility.Code

private class InjectedSplitDecodeCheck(k: Int, names: Seq[String]) extends Module {
  private val codes = names.map(Code.fromString)
  val wordWidth: Int = codes.map(_.width(k)).max
  val io = IO(new Bundle {
    val word = Input(UInt(wordWidth.W))
    val mask = Input(UInt(k.W))
    val inject = Input(Bool())
    val capture = Input(Bool())
    val matches = Output(Vec(codes.size, Bool()))
  })

  for ((code, i) <- codes.zipWithIndex) {
    val word = io.word(code.width(k) - 1, 0)
    val mask = Mux(io.inject, io.mask, 0.U)
    val data = word(k - 1, 0) ^ mask
    val checks = SplitEccDecode.dataErrorCheck(code, io.mask)
    val delta = if (checks.getWidth == 0) checks else Mux(io.inject, checks, 0.U)
    val staged = SplitEccDecode.registeredWithCheckDelta(code, word, data, delta, io.capture)
    val capturedWord = RegEnable(word ^ mask, io.capture)
    val reference = code.decode(capturedWord)
    val expectedData = Mux(reference.uncorrectable, reference.uncorrected, reference.corrected)
    val checksMatch = if (code.width(k) == k) true.B else {
      val received = capturedWord(code.width(k) - 1, k)
      val encode = (data: UInt) => code.encode(data)(code.width(k) - 1, k)
      val expected = Mux(reference.correctable && !reference.uncorrectable, encode(reference.corrected), received)
      reference.restoredChecks(received, true.B, encode) === expected &&
        reference.restoredChecks(received, false.B, encode) === received
    }
    io.matches(i) := staged.uncorrected === reference.uncorrected &&
      staged.corrected === reference.corrected &&
      staged.correctable === reference.correctable &&
      staged.uncorrectable === reference.uncorrectable &&
      staged.correctedForUse === expectedData && staged.correctedWhen(false.B) === staged.uncorrected &&
      reference.correctedForUse === expectedData && checksMatch
  }
}

class InjectedSplitDecodeTest extends AnyFlatSpec with ChiselSim {
  behavior of "Parallel SRAM and fault-injection checks"

  for (k <- Seq(16, 36, 64, 68)) {
    it should s"match decoding the faulted word for all $k-bit cache ECC modes" in {
      val base = Seq("none", "parity", "sec", "secded", "ara_secded")
      val names = if (k == 16 || k == 64) base ++ Seq(s"ara_parity_$k", s"hsiao_$k",
        s"ara_secded_daec_$k", s"ara_dected_bch_$k") else base
      simulate(new InjectedSplitDecodeCheck(k, names)) { c =>
        val random = new scala.util.Random(0x5ecded)
        def verify(word: BigInt, mask: BigInt, inject: Boolean, capture: Boolean): Unit = {
          c.io.word.poke(word.U)
          c.io.mask.poke(mask.U)
          c.io.inject.poke(inject.B)
          c.io.capture.poke(capture.B)
          c.clock.step()
          for ((name, index) <- names.zipWithIndex) {
            withClue(s"$name word=$word mask=$mask inject=$inject capture=$capture: ") {
              c.io.matches(index).expect(true.B)
            }
          }
        }

        for (bit <- 0 until k) {
          val mask = BigInt(1) << bit
          verify(0, mask, inject = true, capture = true)
          verify(mask, mask, inject = true, capture = true)
          verify(0, mask | (BigInt(1) << ((bit + 1) % k)), inject = true, capture = true)
        }
        for (sample <- 0 until 256) {
          verify(BigInt(c.wordWidth, random), BigInt(k, random), inject = sample % 3 != 0, capture = sample % 5 != 0)
        }
        val payload = BigInt(k, random)
        if (k != 64) {
          for (checks <- 0 until (1 << (c.wordWidth - k))) {
            verify((BigInt(checks) << k) | payload, 0, inject = false, capture = true)
          }
        }
      }
    }
  }
}
