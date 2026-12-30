package io.github.kijuky.jade.wasm.common.runtime

import io.github.kijuky.jade.wasm.common.Limits
import run.endive.runtime.ExecutionListener
import run.endive.runtime.Instance
import run.endive.runtime.InterpreterMachine
import run.endive.runtime.MStack
import run.endive.runtime.StackFrame
import run.endive.wasm.types.FunctionType
import run.endive.wasm.types.Instruction
import run.endive.wasm.types.OpCode

import java.util.Deque

/** 1 回の呼び出しで動かした命令の数と、呼び出しのスタックの大きさを数え、上限を超えたら止めます。
  *
  * 数え方は、移動プロトコル（wiki の「WASM エージェントの移動プロトコル」）の「ホストの制限」のとおりです。速さによらず、同じモジュールと同じ入力なら、どのホストでも同じ所で止まります。
  */
private final class EndiveMeter(limits: Limits) extends ExecutionListener {
  // 命令ごとに変わるので、配列にそのまま書きます。動かすスレッドは、同時に 1 つだけです
  private val used = Array(0L)

  def begin(): Unit = {
    used.update(0, 0L)
  }

  override def onExecution(instruction: Instruction, stack: MStack): Unit = {
    EndiveMeter.costs(instruction.opcode.ordinal) match {
      case 0                 => ()
      case EndiveMeter.Sized =>
        take(1 + Integer.toUnsignedLong(stack.peek.toInt))
      case _ => take(1)
    }
  }

  private def take(amount: Long): Unit = {
    val total = used(0) + amount
    used.update(0, total)
    if (total > limits.instructions)
      throw Exhausted(s"ran more than ${limits.instructions} instructions")
  }

  /** 呼び出しを数えながら動かすインタープリターです。 */
  def machine(instance: Instance): InterpreterMachine =
    new InterpreterMachine(instance) {
      private val values = Array(0L)

      override protected def call(
          stack: MStack,
          instance: Instance,
          frames: Deque[StackFrame],
          function: Int,
          arguments: Array[Long],
          references: Array[AnyRef],
          expected: FunctionType,
          returns: Boolean
      ): Array[Long] = {
        def run(): Array[Long] =
          super.call(
            stack,
            instance,
            frames,
            function,
            arguments,
            references,
            expected,
            returns
          )
        // ホストの関数なら、本体はありません
        Option(instance.function(function)).fold(run())(body => {
          val own = arguments.length + body.localTypes.size
          take(1)
          val total = values(0) + own
          if (frames.size >= limits.calls.depth)
            throw Exhausted(s"nested more than ${limits.calls.depth} calls")
          if (total + stack.size > limits.calls.values)
            throw Exhausted(
              s"kept more than ${limits.calls.values} values on the stack"
            )
          values.update(0, total)
          try run()
          finally values.update(0, total - own)
        })
      }
    }
}

private object EndiveMeter {

  /** 1 に加えて、スタックの一番上にある長さも足すことを表します。 */
  private val Sized = 2

  // 何もしないか、制御の構造を表すだけの命令です
  private val free =
    Set(
      OpCode.NOP,
      OpCode.DROP,
      OpCode.BLOCK,
      OpCode.LOOP,
      OpCode.ELSE,
      OpCode.END,
      OpCode.RETURN,
      OpCode.UNREACHABLE
    )

  private val sized =
    Set(
      OpCode.MEMORY_COPY,
      OpCode.MEMORY_FILL,
      OpCode.MEMORY_INIT,
      OpCode.TABLE_COPY,
      OpCode.TABLE_FILL,
      OpCode.TABLE_INIT,
      OpCode.TABLE_GROW
    )

  private val costs: Array[Int] =
    OpCode.values.map(code => {
      if (free.contains(code)) 0
      else if (sized.contains(code)) Sized
      else 1
    })
}

/** 上限を超えました。 */
private final class Exhausted(message: String)
    extends RuntimeException(message) {
  override def toString: String = message
}
