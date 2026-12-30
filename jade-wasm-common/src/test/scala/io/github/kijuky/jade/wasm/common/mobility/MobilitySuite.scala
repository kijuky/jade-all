package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.wasm.common.Counter
import io.github.kijuky.jade.wasm.common.Permission

import scala.collection.mutable
import scala.concurrent.duration.*

/** 移動の決まりです。通信と時計は偽物で、モジュールは実際のものを動かします。 */
class MobilitySuite extends munit.FunSuite {
  private def go(platform: String): String =
    s"go (agent-identifier :name dock@$platform)"

  /** 送られた移動の会話を、`送信者 パフォーマティブ 内容の最初の語` で並べます。 */
  private def talk(world: World): Seq[String] =
    world.sent.toSeq.collect {
      case message if Handoff.isPartOf(message) =>
        val head = message.content.takeWhile(!" )".contains(_))
        val from = message.sender.fold("")(_.name)
        s"$from ${message.performative.wireName} $head)"
    }

  test("状態を持ったまま移り、元の名前に届いたメッセージは転送される") {
    val world = World.reliable("a", "b")
    world.spawn("counter", "a")
    world.request("counter@a", "add")
    world.request("counter@a", go("b"))
    world.advance(1.second)(())
    assertEquals(world.answers.toSeq, Seq("count 1", "arrived 1"))
    assertEquals(world.running, Seq("counter@b"))
    assertEquals(
      talk(world),
      Seq(
        "counter@a request (move)",
        "dock@b agree (move)",
        "counter@a request (create)",
        "counter@b inform (created)",
        "counter@a request (transfer)",
        "counter@b inform (transferred)"
      )
    )

    world.request("counter@a", "add")
    world.request("counter@b", "add")
    world.advance(1.second)(())
    assertEquals(world.answers.toSeq.drop(2).sorted, Seq("count 2", "count 3"))

    // 転送の時間が過ぎると、元の名前は消えます
    world.advance(1.hour)(())
    assertEquals(world.names, Set("dock@a", "dock@b", "counter@b"))
  }

  test("戻ってくると、元の名前に戻り、持っているモジュールは送らない") {
    val world = World.reliable("a", "b")
    world.spawn("counter", "a")
    Seq("b", "a", "b").foreach(platform => {
      world.running.foreach(world.request(_, go(platform)))
      world.advance(1.second)(())
      assertEquals(world.running, Seq(s"counter@$platform"))
      world.running.foreach(world.request(_, "add"))
      world.advance(1.second)(())
    })
    assertEquals(
      world.answers.toSeq,
      Seq(
        "arrived 0",
        "count 1",
        "arrived 1",
        "count 2",
        "arrived 2",
        "count 3"
      )
    )
    assertEquals(
      world.sent.count(_.content.contains(":code \"AGFzbQ")),
      1
    )
    // どちらの名前に送っても、今のロケーションに届きます
    world.request("counter@a", "add")
    world.advance(1.second)(())
    assertEquals(world.answers.last, "count 4")
  }

  test("移動の途中に届いたメッセージは、移った先で順に処理される") {
    val slow =
      World(
        Seq("a", "b"),
        _ => Seq(100.millis),
        _ => false,
        _ => Counter.permissions
      )
    slow.spawn("counter", "a")
    slow.request("counter@a", go("b"))
    slow.request("counter@a", "add")
    slow.advance(250.millis)(())
    slow.request("counter@a", "add")
    slow.advance(5.seconds)(())
    assertEquals(slow.answers.toSeq, Seq("arrived 0", "count 1", "count 2"))
  }

  test("許していない相手や、同じ名前のエージェントが居る所には移れず、元の場所で続ける") {
    val world = World.reliable("a", "b")
    world.spawn("counter", "a")
    world.spawn("counter", "b")
    world.request("counter@a", go("b"))
    world.request("counter@a", "add")
    world.request("counter@a", go("nowhere"))
    world.request("counter@a", "add")
    world.advance(1.second)(())
    assertEquals(
      world.answers.toSeq,
      Seq(
        "stayed 0 (reason already-present)",
        "count 1",
        "stayed 1 (reason unreachable)",
        "count 2"
      )
    )
    assertEquals(world.running.sorted, Seq("counter@a", "counter@b"))
  }

  test("必須の権限を渡さない所には移れず、任意の権限が無い所では拒否される") {
    def permitting(permissions: Permission*): World =
      World(
        Seq("a", "b"),
        _ => Seq(1.milli),
        _ => false,
        _ => permissions
      )
    // 送信は必須です
    val silent = permitting(Permission.moveAnywhere)
    silent.spawn("counter", "a")
    silent.request("counter@a", go("b"))
    silent.request("counter@a", "add")
    silent.advance(1.second)(())
    assertEquals(
      silent.answers.toSeq,
      Seq("stayed 0 (reason not-permitted)", "count 1")
    )
    // 移動は任意です。移れますが、そこから先へは移れません
    val last = permitting(Permission.sendToAnyone)
    last.spawn("counter", "a")
    last.request("counter@a", go("b"))
    last.advance(1.second)(())
    last.request("counter@b", go("a"))
    last.advance(1.second)(())
    assertEquals(last.answers.toSeq, Seq("arrived 0", "forbidden 0"))
    assertEquals(last.running, Seq("counter@b"))
  }

  test("返事が来なければ、元の場所で続け、移動先に作られたものは捨てられる") {
    def isCreated(message: AclMessage) = message.content == "(created)"
    val seen = mutable.Buffer.empty[AclMessage]
    val world =
      World(
        Seq("a", "b"),
        message => {
          if (isCreated(message)) seen += message
          // 最初の 7 回（35 秒分）が届きません
          if (isCreated(message) && seen.size <= 7) Nil else Seq(1.milli)
        },
        _ => false,
        _ => Counter.permissions
      )
    world.spawn("counter", "a")
    world.request("counter@a", go("b"))
    world.advance(20.seconds)(assert(world.running.isEmpty))
    assert(world.names.contains("counter@b"))
    world.advance(1.minute)(())
    assertEquals(world.answers.toSeq, Seq("stayed 0 (reason timeout)"))
    assertEquals(world.running, Seq("counter@a"))
    assert(!world.names.contains("counter@b"))
    assertEquals(world.hosts("b").residents.count, 0)
  }

  test("移動の会話でない依頼や、知らない会話には、受け入れエージェントが拒否を返す") {
    val world = World.reliable("a")
    world.request("dock@a", "hello")
    world.advance(1.second)(())
    assertEquals(world.answers.toSeq, Seq("(reason unsupported)"))
    assertEquals(world.sent.last.performative, Performative.Refuse)
    assert(world.hosts("a").find(Counter.code.kind).isEmpty)
  }
}
