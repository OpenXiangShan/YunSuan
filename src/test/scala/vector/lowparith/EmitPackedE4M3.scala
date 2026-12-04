package yunsuan.vector.lowparith

import chisel3.RawModule
import circt.stage.ChiselStage
import java.nio.file.{Files, Paths}

object EmitPackedE4M3 extends App {
  val root = Paths.get(args(0))
  def emit(name: String, gen: => RawModule): Unit = {
    val dir = Files.createDirectories(root.resolve(name))
    val sv = ChiselStage.emitSystemVerilog(gen, firtoolOpts =
      Array("-disable-all-randomization", "-strip-debug-info", "--lowering-options=disallowLocalVariables,disallowPackedArrays"))
    Files.writeString(dir.resolve("design.sv"), sv)
  }
  (Seq(8, 16)).foreach { lanes =>
    emit(s"mul${lanes}", new PackedE4M3Product(lanes))
  }
}
