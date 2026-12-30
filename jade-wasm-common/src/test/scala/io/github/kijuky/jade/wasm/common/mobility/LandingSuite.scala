package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.wasm.common.Admission
import io.github.kijuky.jade.wasm.common.Counter
import io.github.kijuky.jade.wasm.common.Limits
import io.github.kijuky.jade.wasm.common.WasmHost
import io.github.kijuky.jade.wasm.common.runtime.EndiveRuntime
import scodec.bits.ByteVector

import java.time.Clock

/** 同じプラットフォームのほかのコンテナーに運ぶ中身と、その受け入れです。 */
class LandingSuite extends munit.FunSuite {
  private given Clock = Clock.systemUTC()

  private val id = AgentId("counter@net")

  private def host(limits: Limits, stores: MemoryStore*): WasmHost = {
    val admission =
      Admission.none
        .allow(
          PlatformName("net"),
          Counter.code.kind.hash,
          Counter.permissions*
        )
    stores.headOption.fold(WasmHost(EndiveRuntime, admission, limits))(
      WasmHost(EndiveRuntime, admission, limits, _)
    )
  }

  private def add(agent: Automaton): (Automaton, Seq[String]) = {
    val request =
      AclMessage(Performative.Request, Seq(id), "add")
        .copy(sender = Some(AgentId("me@net")))
    said(agent.receive(request))
  }

  private def said(reaction: Reaction): (Automaton, Seq[String]) =
    reaction.next -> reaction.effects.collect { case Effect.Send(answer) =>
      answer.content
    }

  /** `count 1` まで数えたエージェントです。 */
  private def counted(host: WasmHost): Automaton = {
    val made =
      host.agent(id, Counter.code, Nil).fold(fail(_), identity).begin.next
    add(made) match { case (next, _) => next }
  }

  private def packed(agent: Automaton): ByteVector =
    agent.pack(true).fold(fail(_), identity)

  test("運ばれた先で、続きから動き、移り終えると、元の場所には残らない") {
    val (here, there) = (MemoryStore(() => ()), MemoryStore(() => ()))
    val agent = counted(host(Limits.standard, here))
    val target = host(Limits.standard, there)
    val landing =
      Landing
        .prepare(target, id, packed(agent), false)
        .fold(fail(_), identity)
    def agents(store: MemoryStore) =
      store.entries.keys.count(_.endsWith(".agent"))
    // 動き始めるまでは、両方に残っています
    assertEquals((agents(here), agents(there)), (1, 1))
    agent.departed()
    val moved = landing.claim().fold(fail(_), identity).begin.next
    add(moved) match {
      case (_, answers) => assertEquals(answers, Seq("count 2"))
    }
    assertEquals((agents(here), agents(there)), (0, 1))
    // クリーンアップするのは、動き始める前だけです
    landing.discard()
    assertEquals(agents(there), 1)
  }

  test("取りやめになったものはクリーンアップされ、もう 1 度受け入れられる") {
    val store = MemoryStore(() => ())
    val luggage = packed(counted(host(Limits.standard)))
    val target = host(Limits.standard, store)
    def prepare() = Landing.prepare(target, id, luggage, false)
    val first = prepare().fold(fail(_), identity)
    // 前のものが残っていても、新しいものに替えます
    val second = prepare().fold(fail(_), identity)
    assert(first.claim().isLeft)
    second.discard()
    assert(second.claim().isLeft)
    assertEquals(store.entries.keys.count(_.endsWith(".agent")), 0)
    assert(prepare().flatMap(_.claim()).isRight)
    assertEquals(prepare(), Left(Reason.AlreadyPresent))
    // クローンは、別のエージェントです
    assert(Landing.prepare(target, id, luggage, true).isRight)
  }

  test("受け入れないものは、理由を返し、元の場所で続く") {
    val agent = counted(host(Limits.standard))
    val luggage = packed(agent)
    def refusal(target: WasmHost, bytes: ByteVector) =
      Landing.prepare(target, id, bytes, false).left.toOption
    val stranger =
      WasmHost(EndiveRuntime, Admission.none, Limits.standard)
    assertEquals(refusal(stranger, luggage), Some(Reason.NotAllowed))
    val small = host(Limits.standard.copy(codeSize = 10))
    assertEquals(refusal(small, luggage), Some(Reason.TooLarge))
    val target = host(Limits.standard)
    (0L until luggage.length by 97).foreach(size => {
      assertEquals(
        refusal(target, luggage.take(size)),
        Some(Reason.Unsupported)
      )
    })
    said(agent.stranded(Reason.Unreachable)) match {
      case (stayed, notices) =>
        // モジュールに、最初に理由を通知します
        assertEquals(notices, Seq("stayed 1 (reason unreachable)"))
        add(stayed) match {
          case (_, answers) => assertEquals(answers, Seq("count 2"))
        }
    }
  }

  test("jade-on-blood の書いたものを読める") {
    val move: Handoff.Move =
      Handoff.Move(
        id.localName,
        Identity("id"),
        Counter.code.kind,
        Counter.code.needs,
        "jade_agent_1",
        7,
        3
      )
    val visits =
      """(visits :all (set (visit :conversation "c 1" :from "x@a")))"""
    val parts =
      Seq(
        ByteVector.view(HandoffContent.write(move).getBytes),
        ByteVector.view(visits.getBytes),
        ByteVector(1, 2, 3),
        ByteVector.empty
      )
    val written =
      parts.foldLeft(ByteVector.view("jade-wasm-carry-1\n".getBytes))(
        (before, part) => {
          before ++ ByteVector.fromInt(part.length.toInt) ++ part
        }
      )
    val luggage =
      Luggage(
        move,
        Map(ConversationId("c 1") -> "x@a"),
        Set.empty,
        ByteVector(1, 2, 3),
        None
      )
    assertEquals(Luggage.read(written), Some(luggage))
    assertEquals(Luggage.read(Luggage.write(luggage)), Some(luggage))
  }
}
