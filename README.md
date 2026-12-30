# jade (unofficial)

[JADE](https://jade.tilab.com/) (Java Agent DEvelopment Framework) 4.6.1 を Maven Central から使えるようにする、**非公式**の配布です。Telecom Italia とは関係がありません。

```scala
libraryDependencies += "io.github.kijuky" % "jade-4.6.1" % "<version>"
```

artifactId は元の JADE のバージョン、version はこの配布のバージョンです。`jade-4.6.0` から移るときは、`jade-4.6.0` への依存を外してください。別の名前なので、両方を入れると、同じクラスの入った jar が 2 つ並びます。

| バージョン | artifactId | 必要な Java | 内容 |
|---|---|---|---|
| 2.1.0 以降 | `jade-4.6.1` | 25 以降 | JDK 25 向けのリリースビルドです |
| 2.0.0 | `jade-4.6.0` | 25 以降 | JDK 25 向けのリリースビルドです |
| 1.0.0 | `jade-4.6.0` | 8 以降 | 公式の 4.6.0 の jar と同じバイトコードになるように、Java 5 向けにビルドしたものです |

## jade-for-scala

JADE を Scala 3 らしく書くためのライブラリです。`jade-4.6.1` に依存します。

```scala
libraryDependencies += "io.github.kijuky" %% "jade-for-scala" % "<version>"
```

```scala
import io.github.kijuky.jade.scaladsl.*

import java.nio.file.Files

val echoAgent = ScalaAgent {
  register(Service("echo", self.getLocalName))
  answer { case message @ Performative.Request(content) =>
    message.reply(Performative.Inform, content)
  }
  // どれも受け付けないメッセージは、キューに溜まり続けます。ここでは捨てます
  onUnhandled(_ => ())
}

val directory = Files.createTempDirectory("jade")
val platform = Platform.start(port = 1099, directory = directory)
platform.start("echo", echoAgent)
```

## モジュール

どれも groupId は `io.github.kijuky` で、バージョンは同じです。JADE 本体のほかは Scala 3 のライブラリです。くわしい説明は [Wiki](https://github.com/kijuky/jade/wiki) にあります。

| モジュール | 内容 | 説明 |
|---|---|---|
| `jade-4.6.1` | JADE 本体 | [JADE からの変更点](https://github.com/kijuky/jade/wiki/JADE-からの変更点) |
| `jade-for-scala` | JADE を Scala 3 らしく書くためのライブラリ | [上の例](#jade-for-scala) |
| `jade-on-pekko`、`jade-on-pekko-iiop` | Apache Pekko の上で動く FIPA のプラットフォーム。JADE のコンテナーとも、メインコンテナーともつながります | [jade-on-pekko](https://github.com/kijuky/jade/wiki/jade-on-pekko)、[セキュリティ](https://github.com/kijuky/jade/wiki/jade-on-pekko-のセキュリティ) |
| `jade-on-zio`、`jade-on-zio-iiop` | ZIO の上で動く FIPA のプラットフォーム（実験的） | [jade-on-zio](https://github.com/kijuky/jade/wiki/jade-on-zio) |
| `jade-wasm`、`jade-on-pekko-wasm`、`jade-on-zio-wasm` | WebAssembly で書いたエージェントを、プラットフォームの間で移動させます | [WASM のエージェント](https://github.com/kijuky/jade/wiki/WASM-のエージェント)、[移動プロトコル](https://github.com/kijuky/jade/wiki/WASM-エージェントの移動プロトコル) |
| `jade-common`、`jade-iiop-common`、`jade-wasm-common` | 上のモジュールの共通部分。通常は直接依存に加える必要はありません | [jade-common](https://github.com/kijuky/jade/wiki/jade-common) |

## 開発

ツールのバージョンは [mise](https://mise.jdx.dev/) でそろえます。

```shell
mise install
sbt test
```

結合テストとリリースの手順は [ビルドとリリース](https://github.com/kijuky/jade/wiki/ビルドとリリース) にあります。

## ライセンス

| 対象 | ライセンス |
|---|---|
| `jade`、`jade-common`、`jade-iiop-common`、`jade-on-pekko`、`jade-on-pekko-iiop`、`jade-on-zio`、`jade-on-zio-iiop`、`jade-wasm-common`、`jade-wasm`、`jade-on-pekko-wasm`、`jade-on-zio-wasm` | [GNU Lesser General Public License 2.1](jade/src/main/resources/META-INF/LICENSE) |
| `it/src/test/java`、`it/src/test/resources/test`（公式の JADE のテスト） | [GNU Lesser General Public License 2.1](jade/src/main/resources/META-INF/LICENSE) |
| それ以外 | [Apache License 2.0](LICENSE) |

`jade-common` と `jade-on-pekko` は JADE に依存しませんが、JADE のソースを参照して書いた部分があるので LGPL です。`jade-on-zio` と、IIOP のモジュール（`jade-iiop-common` など）、WASM のモジュール（`jade-wasm-common` など）は、その `jade-common` の上に作っているので LGPL です。

`jade-for-scala` は JADE を依存として使います。組み合わせて配るときは、JADE の LGPL の条件も満たしてください。
