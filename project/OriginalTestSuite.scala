import sbt.*
import sbt.Keys.*

import java.net.URI
import java.nio.file.Files
import java.nio.file.StandardCopyOption
import java.security.MessageDigest
import java.util.HexFormat
import scala.util.Using

/** 公式の JADE のテストを動かす設定です。 */
object OriginalTestSuite {

  /** JUnit 4 のテストを動かすライブラリです。 */
  val junit: ModuleID =
    "com.github.sbt" % "junit-interface" % "0.13.3" % Test

  /** 公式の枠組みで動かすテストです。Java で、Scala のコードを使いません。 */
  val integration: Seq[Setting[?]] =
    Seq(
      // 時間がかかるので、ほかと違い、成功したテストも 1 件ずつ表示します
      Test / testOptions := Seq(
        Tests.Argument(TestFrameworks.MUnit, "--log=success")
      ),
      Test / compileOrder := CompileOrder.JavaThenScala,
      Test / javacOptions ++= Seq("-encoding", "UTF-8", "-nowarn"),
      // DF の登録を保存するテストが使います
      libraryDependencies += "org.hsqldb" % "hsqldb" % "2.7.4" % Test,
      Test / unmanagedJars ++= Def.uncached(
        fetch(target.value).map(jar => {
          Attributed.blank[xsbti.HashedVirtualFileRef](
            fileConverter.value.toVirtualFile(jar.toPath)
          )
        })
      ),
      // アドオンは、クラスパスにあるだけでコンテナーに監視のエージェントを足します。
      // ほかの結合テストが変わらないように、公式のテストを動かす JVM だけに渡します
      Test / fullClasspath := Def.uncached(
        (Test / fullClasspath).value.filterNot(_.data.name == Addon)
      ),
      Test / javaOptions += Def.uncached(
        s"-Doriginal.addon=${fetch(target.value).filter(_.name == Addon).mkString}"
      )
    )

  // 公式のリポジトリにクラスファイルだけがあり、ソースは公開されていません。
  // 再配布はせずに、テストのときに取得します
  private val Commit = "20512a3d4acf9b5c84a20044ab445a26578b556e"

  private val Addon = "jadeMisc.jar"

  // ファイル名と SHA-256 です
  private val Jars =
    Seq(
      "testSuite.jar" -> "f48ed580e84cc115e90ed7e2b6d7a6863b99ade202a536f905ed52ca38575d0c",
      Addon -> "2d7455266cd9ab7ecf4f974c762dc845347e6711b83896078ae732155a718bf2"
    )

  // `directory` に無ければ取得し、中身を確かめて返します
  private def fetch(directory: File): Seq[File] =
    Jars.map({ case (name, digest) =>
      val jar = directory / Commit / name
      if (!jar.exists()) download(name, jar)
      if (sha256(jar) != digest) {
        Files.delete(jar.toPath)
        sys.error(s"$name does not match its SHA-256")
      }
      jar
    })

  private def download(name: String, jar: File): Unit = {
    val source =
      URI(s"https://gitlab.com/jade-project/jade/-/raw/$Commit/lib/$name")
    Files.createDirectories(jar.toPath.getParent)
    val partial = Files.createTempFile(jar.toPath.getParent, name, ".part")
    Using.resource(source.toURL.openStream())(
      Files.copy(_, partial, StandardCopyOption.REPLACE_EXISTING)
    )
    Files.move(partial, jar.toPath, StandardCopyOption.REPLACE_EXISTING)
  }

  private def sha256(jar: File): String =
    HexFormat
      .of()
      .formatHex(
        MessageDigest
          .getInstance("SHA-256")
          .digest(Files.readAllBytes(jar.toPath))
      )
}
