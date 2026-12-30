package io.github.kijuky.jade.common.security

import io.github.kijuky.jade.common.model.ClassName
import io.github.kijuky.jade.common.model.PermissionAction
import io.github.kijuky.jade.common.model.UserName

import java.nio.file.Files

class PolicySuite extends munit.FunSuite {

  // JADE-S のガイドの例と同じ書き方です
  private val policy =
    Policy
      .parse(
        """
          |grant codebase "file:lib/jade.jar" { permission java.security.AllPermission; };
          |// 利用者ごとの権限
          |grant principal jade.security.Name "alice" {
          |  permission jade.security.PlatformPermission "", "create,kill";
          |};
          |grant principal jade.security.Name "bob" {
          |  permission jade.security.AgentPermission
          |    "agent-owner=bob,container-owner=bob,agent-name=bob-*", "create";
          |  permission jade.security.AgentPermission "agent-class=a.b.*", "kill";
          |};
          |/* 誰でも送れます */
          |grant principal jade.security.Name "*" {
          |  permission jade.security.MessagePermission "", "send-to";
          |};
          |""".stripMargin
      )
      .fold(sys.error, identity)

  private def create(name: String, owner: String) =
    Accesses.agent(
      PermissionAction("create"),
      name,
      Some(UserName(owner)),
      None,
      Some(UserName(owner))
    )

  test("ユーザーに許した操作だけができる") {
    assert(
      policy.allows(Some("alice"), Accesses.platform(PermissionAction("kill")))
    )
    assert(
      !policy.allows(Some("bob"), Accesses.platform(PermissionAction("kill")))
    )
    assert(!policy.allows(None, Accesses.platform(PermissionAction("kill"))))
  }

  test("条件のワイルドカードとクラスのパッケージ") {
    assert(policy.allows(Some("bob"), create("bob-1@net", "bob")))
    assert(!policy.allows(Some("bob"), create("eve@net", "bob")))
    assert(!policy.allows(Some("bob"), create("bob-1@net", "alice")))
    def kill(className: String) =
      Accesses.agent(
        PermissionAction("kill"),
        "x",
        None,
        Some(ClassName(className)),
        None
      )
    assert(policy.allows(Some("bob"), kill("a.b.c.D")))
    assert(!policy.allows(Some("bob"), kill("a.c.D")))
  }

  test("`*` に許した操作は、誰でもできる") {
    assert(policy.allows(None, Accesses.send("x@net", None)))
  }

  test("書き方の誤りは読めない") {
    assert(Policy.parse("grant principal {").isLeft)
  }

  test("ユーザー名とパスワードを、ファイルと Cmdline の書き方で確かめる") {
    val file = Files.createTempFile("passwords", ".txt")
    Files.writeString(file, "alice secret\nbob word\n")
    val authenticator = Authenticator.passwordFile(file)
    assertEquals(
      Credentials.parse("alice:secret").map(authenticator.authenticate),
      Some(true)
    )
    assert(!authenticator.authenticate(Credentials(UserName("alice"), "word")))
    assertEquals(Credentials.parse("alice"), None)
  }
}
