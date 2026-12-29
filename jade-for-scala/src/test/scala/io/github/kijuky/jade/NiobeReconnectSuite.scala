package io.github.kijuky.jade

import jade.imtp.leap.BackEndSkel
import jade.imtp.leap.Dispatcher
import jade.imtp.leap.FrontEndStub
import jade.imtp.leap.nio.NIOBEDispatcher
import jade.util.leap.Properties

/** BEManagementService が使う BackEnd です。 */
class NiobeReconnectSuite extends InpReconnectSuite {

  private def set(
      dispatcher: NIOBEDispatcher,
      name: String,
      value: AnyRef
  ): Unit = {
    val field = classOf[NIOBEDispatcher].getDeclaredField(name)
    field.setAccessible(true)
    field.set(dispatcher, value)
  }

  /** NIOBEDispatcher の内部クラスを作ります。 */
  private def create(
      dispatcher: NIOBEDispatcher,
      name: String,
      types: Seq[Class[?]],
      arguments: Seq[AnyRef]
  ): AnyRef = {
    val constructor =
      Class
        .forName(s"${classOf[NIOBEDispatcher].getName}$$$name")
        .getDeclaredConstructor(classOf[NIOBEDispatcher] +: types*)
    constructor.setAccessible(true)
    constructor.newInstance(dispatcher +: arguments*).asInstanceOf[AnyRef]
  }

  override protected def newBackEnd(
      newStub: Dispatcher => FrontEndStub
  ): BackEnd = {
    val dispatcher = NIOBEDispatcher()
    val stub = newStub(dispatcher)
    set(dispatcher, "myProperties", Properties())
    set(
      dispatcher,
      "inpManager",
      create(
        dispatcher,
        "InputManager",
        Seq(classOf[Int], classOf[FrontEndStub]),
        Seq(Int.box(0), stub)
      )
    )
    set(
      dispatcher,
      "outManager",
      create(
        dispatcher,
        "OutputManager",
        Seq(classOf[Int], classOf[BackEndSkel], classOf[Long]),
        // FrontEnd からのコマンドは処理しません
        Seq(Int.box(0), BackEndSkel(None.orNull), Long.box(60000))
      )
    )
    BackEnd(dispatcher, stub)
  }
}
