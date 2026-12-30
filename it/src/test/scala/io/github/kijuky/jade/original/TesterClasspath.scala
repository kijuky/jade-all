package io.github.kijuky.jade.original

import io.github.kijuky.jade.pekko.interop.JadeProcesses

import java.io.File
import java.io.FileOutputStream
import java.net.URI
import java.nio.file.FileSystems
import java.nio.file.Files
import java.nio.file.Path
import java.util.zip.ZipEntry
import java.util.zip.ZipOutputStream
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** 公式のテストを動かすフォルダーに、クラスパスと、移動のテストが使う jar を用意します。
  *
  * 移動のテストは、送る先に無いクラスを jar から送ります。そのクラスを、クラスパスから外します。
  * jar の名前と中身は、公式の `build.xml` の `separate` と同じです。
  */
private[original] object TesterClasspath {
  private val Separate = "test/mobility/separate/"

  private val MobilityJars =
    Map(
      "separate.jar" -> Separate,
      "separate-behaviours.jar" -> s"${Separate}behaviours/",
      "test_mobility_separate_dummy_DummyAgent.jar" -> s"${Separate}dummy/",
      "testJarAgent.jar" -> s"${Separate}jar/"
    )

  def prepare(directory: Path): String = {
    val tests =
      Path.of(getClass.getProtectionDomain.getCodeSource.getLocation.toURI)
    val kept = directory.resolve("tests.jar")
    withRoot(tests)(root => {
      write(root, kept)(!_.startsWith(Separate))
      MobilityJars.foreach({ case (name, folder) =>
        write(root, directory.resolve(name))(isDirectly(folder))
      })
    })
    val entries =
      JadeProcesses.classpath
        .split(File.pathSeparator)
        .map(entry => if (Path.of(entry) == tests) kept.toString else entry)
    // アドオンは、ほかのテストに影響するので、sbt がクラスパスの代わりにここに渡します
    (entries :+ System.getProperty("original.addon"))
      .mkString(File.pathSeparator)
  }

  private def isDirectly(folder: String)(name: String): Boolean =
    name.startsWith(folder) && !name.drop(folder.length).contains('/')

  // sbt は、テストのクラスをフォルダーか jar で渡します
  private def withRoot(tests: Path)(use: Path => Unit): Unit =
    if (Files.isDirectory(tests)) use(tests)
    else
      Using.resource(
        FileSystems.newFileSystem(
          URI.create(s"jar:${tests.toUri}"),
          Map().asJava
        )
      )(jar => use(jar.getPath("/")))

  private def write(root: Path, jar: Path)(keep: String => Boolean): Unit =
    Using.resource(ZipOutputStream(FileOutputStream(jar.toFile)))(output => {
      Using
        .resource(Files.walk(root))(_.toList.asScala.toSeq)
        .map(file => entry(root, file) -> file)
        .filter({ case (name, _) => name.nonEmpty && keep(name) })
        .foreach({ case (name, file) =>
          output.putNextEntry(ZipEntry(name))
          if (!Files.isDirectory(file)) Files.copy(file, output)
          output.closeEntry()
        })
    })

  // フォルダーも書きます。BeanOntology が、パッケージのクラスを探すのに使います
  private def entry(root: Path, file: Path): String = {
    val name = root.relativize(file).toString
    if (Files.isDirectory(file) && name.nonEmpty) s"${name.stripSuffix("/")}/"
    else name
  }
}
