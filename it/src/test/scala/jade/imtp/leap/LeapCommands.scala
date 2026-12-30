package jade.imtp.leap

import jade.core.HorizontalCommand

/** JADE がコンテナー間で送るコマンドのバイト列を作ります。JADE の外から見えないので、JADE のパッケージに置きます。 */
object LeapCommands {
  def accept(node: Int, command: HorizontalCommand): Array[Byte] = {
    val carrier = Command(Command.ACCEPT_COMMAND, node)
    carrier.addParam(command)
    val helper = Option.empty[StubHelper].orNull
    val out = DeliverableDataOutputStream(helper)
    out.serializeCommand(carrier)
    out.getSerializedByteArray
  }
}
