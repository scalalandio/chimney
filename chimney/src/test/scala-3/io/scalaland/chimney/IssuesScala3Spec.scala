package io.scalaland.chimney

import io.scalaland.chimney.dsl.*
import scala.annotation.unused

class IssuesScala3Spec extends ChimneySpec {

  test("fix issue #625 (correct case picked for simple lowercase enum transformation)") {
    import io.scalaland.chimney.fixtures.Issue625.*

    Enum1.solo.transformInto[Enum2] ==> Enum2.solo
    Enum1.team.transformInto[Enum2] ==> Enum2.team
    Enum1.school.transformInto[Enum2] ==> Enum2.school
  }

  test("fix issue #592 (givens in companion)") {
    case class Foo(a: Int, b: String)
    case class Bar(a: Int, b: String)
    case class Baz(a: Int)
    object Foo {
      given totalTransformer: Transformer[Foo, Bar] =
        Transformer.define[Foo, Bar].withFieldConst(_.a, 10).buildTransformer
      given partialTransformer: PartialTransformer[Foo, Bar] =
        PartialTransformer.define[Foo, Bar].withFieldConst(_.a, 20).buildTransformer
      given patcher: Patcher[Foo, Baz] = (_, baz) => Foo(baz.a, "patched")
    }

    Foo(1, "value").transformInto[Bar] ==> Bar(10, "value")
    Foo(1, "value").transformIntoPartial[Bar].asOption.get ==> Bar(20, "value")
    Foo(1, "value").patchUsing(Baz(30)) ==> Foo(30, "patched")
  }

  group("fix issue #758 (exported Type)") {
    object Issue758 {
      object Inner {
        case class Foo(a: Int, b: String)
        trait Bar {}
      }
      export Inner.{Bar, Foo}
    }

    @unused case class Foo2(a: Int)
    @unused case class Foo3(a: Int, b: String)
    @unused case class Bar2()

    import Issue758.Foo
    test("case class") {
      Foo2(1).into[Foo].withFieldConst(_.b, "value").transform ==> Foo(1, "value")
    }

    test("case class transformInto") {
      Foo3(1, "value").transformInto[Foo] ==> Foo(1, "value")
    }

    import Issue758.Bar
    test("trait") {
      val error = compileErrors("Bar2().into[Bar].transform")
      error.check(
        "Chimney can't derive transformation from",
        "derivation from bar2: io.scalaland.chimney.IssuesScala3Spec.Bar2 to io.scalaland.chimney.IssuesScala3Spec.Issue758.Inner.Bar is not supported in Chimney!"
      )
    }
  }
  group("fix issue #986 (exported sealed Type)") {
    object Issue986 {
      object Inner {
        sealed trait Id
        object Id {
          case class Foo(value: String) extends Id
        }
        enum Color {
          case Red, Blue
        }
      }
      export Inner.{Color, Id}
    }

    import Issue986.{Color, Id}
    case class Foo(id: Id, color: Color)
    case class Bar(id: Id, color: Color)

    test("sealed trait and enum") {
      Foo(Id.Foo("a"), Color.Red).transformInto[Bar] ==> Bar(Id.Foo("a"), Color.Red)
    }

    test("sealed trait and enum transformIntoPartial") {
      Foo(Id.Foo("a"), Color.Red).transformIntoPartial[Bar].asOption ==> Some(Bar(Id.Foo("a"), Color.Red))
    }
  }

  test("fix issue #818 (deterministic case class to tuple field ordering)") {
    case class Request(id: String, isPublic: Boolean)
    Request("abc", true).transformInto[(String, Boolean)] ==> ("abc", true)
  }

  group("fix issue #857 (inline def reuse with enableDefaultValues)") {

    test("generic inline transformer with enableDefaultValues should work") {
      import io.scalaland.chimney.fixtures.Issue857.*

      val userHydrator: EntityHydrator[CreateUser, User] = EntityHydrator.make[CreateUser, User]
      userHydrator.touch(CreateUser("joe shmoe")) ==> User(13, "joe shmoe")
    }

    test("generic inline transformer with enableDefaultValues and default values should work") {
      import io.scalaland.chimney.fixtures.Issue857.*

      val messageHydrator: EntityHydrator[CreateMessage, Message] = EntityHydrator.make[CreateMessage, Message]
      messageHydrator.touch(CreateMessage("awesome message")) ==> Message(13, "awesome message", None)
    }
  }

  group("fix issue #835 (enableInheritedAccessors for scala 3)") {

    test("val") {

      import io.scalaland.chimney.fixtures.Issue835.*

      val e = new IdStatusEntity(0, "status")
      val a = e.into[IdStatus].enableInheritedAccessors
      a.transform ==> IdStatus(e.id, e.status)
    }

    test("getter") {

      import io.scalaland.chimney.fixtures.Issue835.*

      val e = new IdStatusGetter(0, "status")
      e.into[IdStatus].enableInheritedAccessors.enableBeanGetters.transform ==> IdStatus(e.getId, e.status)
    }
  }

  group("fix issue #962 (transforming opaque types into Options of opaque types)") {
    import io.scalaland.chimney.fixtures.issue962.*

    test("opaque type into the same opaque type") {
      Foo(MyInt(1), MyString("x")).transformInto[Bar] ==> Bar(MyInt(1), MyString("x"))
    }

    test("opaque type into Option of the same opaque type") {
      Foo(MyInt(1), MyString("x")).transformInto[Baz] ==> Baz(Some(MyInt(1)), Some(MyString("x")))
      Foo(MyInt(1), MyString("x")).transformIntoPartial[Baz].asOption ==> Some(
        Baz(Some(MyInt(1)), Some(MyString("x")))
      )
    }

    test("Option of opaque type into opaque type") {
      Baz(Some(MyInt(1)), Some(MyString("x"))).transformIntoPartial[Foo].asOption ==> Some(
        Foo(MyInt(1), MyString("x"))
      )
      Baz(None, Some(MyString("x"))).transformIntoPartial[Foo].asOption ==> None
    }

    test("opaque type into Option of its underlying type and back") {
      MyString("x").transformInto[Option[String]] ==> Some("x")
      MyInt(1).transformInto[Option[Int]] ==> Some(1)
      "x".transformInto[Option[MyString]] ==> Some(MyString("x"))
      1.transformInto[Option[MyInt]] ==> Some(MyInt(1))
    }
  }

  group("fix issue #998 (non-public enums)") {
    import io.scalaland.chimney.fixtures.issue998.*

    test("private[pkg] enum derived inside the enum") {
      ColorDto.Red.toDomain ==> Color.Red
      ColorDto.Blue.toDomain ==> Color.Blue
    }

    test("private[pkg] enum derived inside the package") {
      ColorDto.Red.transformInto[Color] ==> Color.Red
      Color.Blue.transformInto[ColorDto] ==> ColorDto.Blue
      ColorDto.Blue.transformIntoPartial[Color].asOption ==> Some(Color.Blue)
    }

    test("private enum derived inside its enclosing object") {
      secretRoundTrip(shown = true) ==> "Shown"
      secretRoundTrip(shown = false) ==> "Hidden"
    }
  }
}
