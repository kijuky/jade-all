package io.github.kijuky.jade.wasm.common

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.wasm.common.runtime.EndiveRuntime
import scodec.bits.ByteVector

import java.time.Clock
import java.time.Instant
import java.time.ZoneId
import java.time.ZoneOffset
import java.util.concurrent.atomic.AtomicReference

/** モジュールが送れる相手と、量です。 */
class SendingSuite extends munit.FunSuite {
  private val id = AgentId("counter@jade", Seq(TransportAddress("http://own")))
  private val evil = ":addresses (sequence http://evil)"

  // far の場所だけを知っています
  private def places(platform: PlatformName): Seq[TransportAddress] =
    if (platform == PlatformName("far")) Seq(TransportAddress("http://far"))
    else Nil

  private def started(permissions: Permission*)(using Clock): Guest = {
    val guest =
      Guest
        .load(
          EndiveRuntime,
          Counter.code.bytes,
          Reach(id, permissions, places),
          Limits.standard
        )
        .fold(fail(_), identity)
    assertEquals(guest.start(ByteVector.empty), Right(Step.empty))
    guest
  }

  private def told(guest: Guest, content: String): Step =
    guest
      .receive(
        AclMessage(Performative.Request, Seq(id), content)
          .copy(sender = Some(AgentId("asker@jade")))
      )
      .fold(fail(_), identity)

  /** `slots` を持つメッセージを送らせ、送られたものを返します。 */
  private def said(permissions: Permission*)(slots: String): Seq[AclMessage] = {
    given Clock = Clock.systemUTC()
    told(started(permissions*), s"say (request $slots :content said)").sent
      .filter(_.content == "said")
  }

  private def to(name: String): String =
    s":receiver (set (agent-identifier :name $name))"

  test("AMS と DF には、名指しで許されたときだけ送れる") {
    val names =
      Seq(
        "ams@jade",
        "AMS@Jade",
        "Df@other",
        "ams",
        "\" ams@jade \"",
        "amſ@jade"
      )
    val broad = Seq(Permission.sendToAnyone, Permission.send("@jade"))
    names.foreach(name => {
      assertEquals(said(broad*)(to(name)), Nil, name)
    })
    assertEquals(said(broad*)(to("amsterdam@jade")).size, 1)
    val named = Permission.send("ams@jade")
    assertEquals(said(named)(to("AMS@jade")).size, 1)
    assertEquals(said(named)(to("df@jade")), Nil)
  }

  test("返信先にも、送れる相手と自分しか書けない") {
    val echo = Permission.send("echo@jade")
    def replyTo(name: String) =
      s"${to("echo@jade")} :reply-to (set (agent-identifier :name $name $evil))"
    assertEquals(said(echo)(replyTo("other@jade")), Nil)
    assertEquals(said(Permission.sendToAnyone)(replyTo("ams@jade")), Nil)
    assertEquals(
      said(echo)(replyTo("counter@jade")).map(_.replyTo),
      Seq(Seq(id))
    )
  }

  test("相手を絞った権限では、モジュールの書いたアドレスを使わない") {
    def addresses(permission: Permission) =
      said(permission)(
        s":receiver (set (agent-identifier :name echo@far $evil))"
      ).flatMap(_.receivers).map(_.addresses)
    val known = Seq(Seq(TransportAddress("http://far")))
    assertEquals(addresses(Permission.send("echo@far")), known)
    assertEquals(addresses(Permission.send("@far")), known)
    assertEquals(
      addresses(Permission.sendToAnyone),
      Seq(Seq(TransportAddress("http://evil")))
    )
  }

  test("エンベロープを書き換える文字のある名前やアドレスには、送れない") {
    val injected = "x@far</name><name>ams@far"
    assertEquals(said(Permission.sendToAnyone)(to(injected)), Nil)
    assertEquals(
      said(Permission.sendToAnyone)(
        ":receiver (set (agent-identifier :name x@far " +
          ":addresses (sequence http://far</url><url>http://evil)))"
      ),
      Nil
    )
  }

  test("1 回の呼び出しで送れる数には、上限がある") {
    given Clock = Clock.systemUTC()
    val guest = started(Permission.sendToAnyone)
    assertEquals(told(guest, "flood").sent.size, Limits.standard.perCall.count)
    // 拒否されたことは、モジュールに伝わります
    assertEquals(told(guest, "add").sent.map(_.content), Seq("count 4"))
  }

  test("1 分の間に送れる数にも上限があり、過ぎればまた送れる") {
    val clock = TickingClock()
    given Clock = clock
    val guest = started(Permission.sendToAnyone)
    val sent = Seq.fill(20)(told(guest, "flood").sent.size).sum
    assertEquals(sent, Limits.standard.perMinute.count)
    clock.at.updateAndGet(_.plusSeconds(60))
    assertEquals(told(guest, "flood").sent.size, Limits.standard.perCall.count)
  }

  test("宛先の数だけ送ったものとして数える") {
    val many = Seq.fill(101)("(agent-identifier :name echo@jade)")
    def receivers(count: Int) =
      s":receiver (set ${many.take(count).mkString(" ")})"
    assertEquals(said(Permission.sendToAnyone)(receivers(100)).size, 1)
    assertEquals(said(Permission.sendToAnyone)(receivers(101)), Nil)
    // 50 KB を 50 の相手に送ると、1 回の上限を超えます
    val large = s"${receivers(50)} :language ${"x" * 50000}"
    assertEquals(said(Permission.sendToAnyone)(large), Nil)
  }

  test("ログに出力できる数にも、上限がある") {
    given Clock = Clock.systemUTC()
    val step =
      told(started(Permission.sendToAnyone, Permission.log), "chatter")
    assertEquals(step.logged.size, Limits.standard.perCall.count)
  }
}

private final class TickingClock extends Clock {
  val at: AtomicReference[Instant] = AtomicReference(Instant.EPOCH)

  override def instant: Instant = at.get()

  override def getZone: ZoneId = ZoneOffset.UTC

  override def withZone(zone: ZoneId): Clock = this
}
