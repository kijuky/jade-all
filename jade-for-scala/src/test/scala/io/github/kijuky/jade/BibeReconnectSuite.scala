package io.github.kijuky.jade

import jade.imtp.leap.Dispatcher
import jade.imtp.leap.FrontEndStub
import jade.imtp.leap.JICP.BIBEDispatcher

/** JICPServer が使う BackEnd です。 */
class BibeReconnectSuite extends InpReconnectSuite {

  override protected def newBackEnd(
      newStub: Dispatcher => FrontEndStub
  ): BackEnd = {
    val dispatcher = BIBEDispatcher()
    val stub = newStub(dispatcher)
    val field = classOf[BIBEDispatcher].getDeclaredField("myStub")
    field.setAccessible(true)
    field.set(dispatcher, stub)
    BackEnd(dispatcher, stub)
  }
}
