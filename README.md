# jade (unofficial)

[JADE](https://jade.tilab.com/) (Java Agent DEvelopment Framework) 4.6.1 を Maven Central から使えるようにする、**非公式**の配布です。Telecom Italia とは関係がありません。

```xml
<dependency>
  <groupId>io.github.kijuky</groupId>
  <artifactId>jade-4.6.1</artifactId>
  <version>...</version>
</dependency>
```

artifactId は元の JADE のバージョン、version はこの配布のバージョンです。

## 由来

- ソースは [dpsframework/jade-platform](https://github.com/dpsframework/jade-platform) の [`745bb82`](https://github.com/dpsframework/jade-platform/commit/745bb82) のものです。Java のソースは、変更の記録の行のほかは変更していません。
- 同梱されていた `org/omg` などは外し、[GlassFish CORBA](https://github.com/eclipse-ee4j/orb) などへの依存にしています。

## ビルド

JDK 8 (CI は Zulu) でビルドします (`mvn verify`)。公式の jar に合わせて、Java 5 向けのクラスを作るためです。

## リリース

`v1.0.0` の形式のタグを push すると、GitHub Actions が署名して Central に公開します。**確認の操作はなく、公開したバージョンは取り消せません。**

## ライセンス

[GNU Lesser General Public License 2.1](LICENSE)
