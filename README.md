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

## 開発

ツールのバージョンは [mise](https://mise.jdx.dev/) でそろえます。

```shell
mise install
sbt package
```

## ライセンス

| 対象 | ライセンス |
|---|---|
| `jade` | [GNU Lesser General Public License 2.1](jade/src/main/resources/META-INF/LICENSE) |
| それ以外 | [Apache License 2.0](LICENSE) |
