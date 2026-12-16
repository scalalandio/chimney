package io.scalaland.chimney.fixtures

import io.scalaland.chimney.{PartialTransformer, Transformer}
import io.scalaland.chimney.partial

object foo {
  import io.scalaland.chimney.dsl.*

  sealed trait A extends Product with Serializable
  sealed trait AA extends A
  case object A1 extends AA

  object into {
    sealed trait A extends Product with Serializable
    sealed trait AA extends A
    case object A1 extends AA
  }

  def convert(a: A): into.A = a.transformInto[into.A]
}

case class VC(x: String) extends AnyVal

object tag {
  def apply[Tag] = new Tagger[Tag]

  trait Tagged[Tag]
  type @@[+A, Tag] = A & Tagged[Tag]

  class Tagger[Tag] {
    def apply[A](a: A): A @@ Tag = a.asInstanceOf[A @@ Tag]
  }
}

object Issue108 {
  case class Foo(i: FooA)

  sealed trait FooA extends Product with Serializable

  object FooA {
    case object A0 extends FooA
  }

  case class Bar(i: BarA)

  sealed trait BarA extends Product with Serializable

  object BarA {
    case object A0 extends BarA
  }
}

object Issue149 {
  case class EntryId(id: Int)
  case class EntryT[Id](id: Id)
  case class Patch(id: EntryId)

  case class Data[F[_]](name: F[String])
  case class Real(name: String)

  case class Data3(x: Int)
  case class Patch3[F[_]](x: F[Int])
}

object Issue156 {

  object internal {
    case class Event(venue: Venue)

    sealed trait Venue {
      def name: String
    }

    case class ManuallyFilled(name: String) extends Venue
  }

  object dto {
    case class Event(venue: Venue)
    case class Venue(name: String)
  }
}

object Issue199 {

  sealed trait A
  object A {
    case class Foo(s: String) extends A
    case class Bar(kvs: Map[String, Int]) extends A
  }

  sealed trait B
  object B {
    case class Foo(s: String) extends B
    case class Bar(kvs: Map[String, Int]) extends B
  }

  sealed trait C
  object C {
    case class Foo(s: String) extends C
    case class Bar(keys: Seq[String], values: Seq[Int]) extends C
  }

  val barToBarTransformer: Transformer[A.Bar, C.Bar] = aBar => {
    val (keys, values) = aBar.kvs.unzip
    C.Bar(keys = keys.toSeq, values = values.toSeq)
  }

  val barToCTransformer: Transformer[A.Bar, C] = aBar => {
    val (keys, values) = aBar.kvs.unzip
    C.Bar(keys = keys.toSeq, values = values.toSeq)
  }

  case class Bag[A0](xs: Seq[A0])
}

object Issue210 {
  sealed abstract class A(val value: Int)
  object A {
    sealed trait Recognized extends A
    case object Foo extends A(0) with A.Recognized
    case object Bar extends A(1) with A.Recognized
    final case class Unrecognized(unrecognizedValue: Int) extends A(unrecognizedValue)
  }

  sealed trait B
  object B {
    case object Foo extends B
    case object Bar extends B
  }
}

object Issue212 {
  sealed trait OneOf

  case class Something(intValue: Int) extends OneOf
  case class SomethingElse(stringValue: String) extends OneOf

  object proto {
    case class SomethingMessage(intValue: Int)
    case class SomethingElseMessage(stringValue: String)

    sealed trait OneOf
    case class Something(value: SomethingMessage) extends OneOf
    case class SomethingElse(value: SomethingElseMessage) extends OneOf
    case object Empty extends OneOf
  }
}

object Issue228 {
  sealed trait Source
  object Source {
    case class Value1(v: Int) extends Source
    case object Empty extends Source
  }

  sealed trait Target
  object Target {
    case class Value1(v: Int) extends Target
  }
}

object Issue291 {
  final class GenericValueClass[A](val value: A) extends AnyVal

  case class Bar(address: GenericValueClass[String])
  case class Foo(address: Option[GenericValueClass[String]])
}

object Issue297 {
  case class Foo(value: String) extends AnyVal
  case class Bar(value: String)
  case class Bar2(value: String, number: Int)
}

object Issue400 {
  case class Foo(value: String)
  case class Bar(var value: String)
  case class Bar2(var value: String, var value2: String = "ok")
}

object Issue403 {
  class Foo {
    def baz1(): String = "test"
  }

  class Bar {
    private var baz = ""
    def getBaz2(): String = baz
    def setBaz2(baz: String): Unit = this.baz = baz
  }
}

object Issue434 {
  case class MyClass(x: Int, y: Int, z: String, zz: Option[Int])
}

object Issue498 {
  sealed trait Foo
  object Foo {
    case class Sub1(a: String) extends Foo
    case class Sub2(a: String) extends Foo
  }

  sealed trait Bar {
    def b: Int
  }
  object Bar {
    case class Sub1(a: String, b: Int) extends Bar
    case class Sub2(a: String, b: Int) extends Bar
  }
}

object Issue579 {
  case class Foo(bar: Option[Bar])
  case class Bar(baz: List[Baz])
  case class Baz(a: Int, b: String, c: Double)
}

object Issue479 {
  sealed trait color
  object color {
    case object orange extends color
    case object pink extends color
    case object yellow extends color
  }

  sealed trait Target
  object Target {
    case class Impl(value: String) extends Target
  }
}

object Issue683 {
  sealed trait Proto extends Product with Serializable
  object Proto {
    case class Foo(a: Int) extends Proto
    case object Empty extends Proto
  }

  sealed trait Domain extends Product with Serializable
  object Domain {
    case class Foo1(a: Int) extends Domain
  }

  implicit def handleEmpty[To]: PartialTransformer[Proto.Empty.type, To] =
    (_: Proto.Empty.type, _: Boolean) => partial.Result.fromEmpty[To]
}

object Issue741 {
  case class Item(id: String, data: String)
  case class ItemOptional(entry: Option[Item])

  case class GItem(id: String, data: String)
  case class GItemOptional(entry: Option[GItem])
}

object Issue673 {
  // A value typed as an intersection `HasName with HasAge` used to expose NONE of the members declared by its
  // parts on Scala 3 (the AndType's `typeSymbol` is `NoSymbol`), so derivation could not see `name`/`age`.
  trait HasName { def name: String }
  trait HasAge { def age: Int }

  case class Person(name: String, age: Int)
}

object Issue718 {
  case class A_inner_inner(fieldA_A: String)
  case class A_inner(fieldA: Option[A_inner_inner])
  case class A(field: List[A_inner])

  case class B_inner_inner(fieldB_B: String)
  case class B_inner(fieldB: Option[B_inner_inner])
  case class B(field: List[B_inner])
}

object Issue707 {
  // A GENERIC sealed hierarchy whose leaves fix the type parameter to a concrete type.
  sealed trait DomainModel[A]
  object DomainModel {
    case object Foo extends DomainModel[String]
    case object Bar extends DomainModel[String]
  }

  // ...transformed into a NON-generic sealed hierarchy.
  sealed trait ApiModel
  object ApiModel {
    case object Foo extends ApiModel
    case object Bar extends ApiModel
  }

  // The same, but recursive (the shape from the original report).
  sealed trait DomainTree[A]
  object DomainTree {
    case class Node[A](inner: DomainTree[A]) extends DomainTree[A]
    case object Leaf extends DomainTree[String]
  }

  sealed trait ApiTree
  object ApiTree {
    case class Node(inner: ApiTree) extends ApiTree
    case object Leaf extends ApiTree
  }
}

object Issue720 {
  // Cross-Scala target (sealed hierarchy of case objects) for the method-bearing Java enum in
  // javafixtures/jissue720/Side.java.
  sealed trait ScalaSide extends Product with Serializable
  object ScalaSide {
    case object LEFT extends ScalaSide
    case object RIGHT extends ScalaSide
  }
}

object Issue739 {
  // Transforming from Tuple10 and onwards (by position) used to fail to derive.
  case class Order10(
      f1: String,
      f2: String,
      f3: String,
      f4: String,
      f5: String,
      f6: String,
      f7: String,
      f8: String,
      f9: String,
      f10: String
  )

  case class Order22(
      f1: Int,
      f2: Int,
      f3: Int,
      f4: Int,
      f5: Int,
      f6: Int,
      f7: Int,
      f8: Int,
      f9: Int,
      f10: Int,
      f11: Int,
      f12: Int,
      f13: Int,
      f14: Int,
      f15: Int,
      f16: Int,
      f17: Int,
      f18: Int,
      f19: Int,
      f20: Int,
      f21: Int,
      f22: Int
  )
}

object Issue935 {
  sealed trait Foo
  object Foo {
    case object Default extends Foo
    case object A extends Foo
  }

  sealed trait Bar
  object Bar {
    case object A extends Bar
  }
}

object Issue899 {
  import io.scalaland.chimney.dsl.*

  // A case class member computed as `this.transformInto[B]` (NO explicit type) used to crash the Scala 2.13
  // derivation with `CyclicReference: illegal cyclic reference involving value foo`; it works on Scala 3. The
  // regression check is that this object COMPILES on both.
  case class A() {
    val foo = this.transformInto[B]
  }
  case class B()
}

object Issue960 {
  // A type alias whose arguments don't line up with the aliased class's type params (3 params vs 1 argument) used to
  // crash Scala 3 Patcher derivation with an IndexOutOfBoundsException in `Substituters.substParams`.
  final class P[R, E, A] private (val a: Int)
  object P { def make[A](a: Int): P[Any, Nothing, A] = new P(a) }
  type U[A] = P[Any, Nothing, A]

  case class Target(x: U[String], y: Int)
  case class Patch(x: U[String])

  // Same with a public constructor - it crashed already on 1.11.0.
  final class PublicP[R, E, A](val a: Int)
  type PublicU[A] = PublicP[Any, Nothing, A]

  case class PublicTarget(x: PublicU[String], y: Int)
  case class PublicPatch(x: PublicU[String])
}

object Issue966 {
  import io.scalaland.chimney.{PartialTransformer, Transformer}
  import io.scalaland.chimney.partial.Result

  final case class Dto(Id: String, LeadId: Option[String], ContactId: Option[String])
  final case class View(id: String, prospect: String)
  final case class Empty()

  // failFast is not used when there is at most 1 partial field
  val dtoToView: PartialTransformer[Dto, View] =
    Transformer
      .definePartial[Dto, View]
      .withFieldRenamed(_.Id, _.id)
      .withFieldComputedPartial(_.prospect, dto => Result.fromOption(dto.ContactId.orElse(dto.LeadId)))
      .buildTransformer

  // the source is not used when all fields are constant
  val totalConstOnly: Transformer[Dto, View] =
    Transformer.define[Dto, View].withFieldConst(_.id, "const").withFieldConst(_.prospect, "const").buildTransformer
  val partialConstOnly: PartialTransformer[Dto, View] =
    Transformer
      .definePartial[Dto, View]
      .withFieldConst(_.id, "const")
      .withFieldConst(_.prospect, "const")
      .buildTransformer
}

object NestedSubtypeOverrides {

  final case class Plain(value: Int)

  sealed trait Source
  object Source {
    sealed trait Nested extends Source
    final case class First(value: Int) extends Nested
    final case class Second(value: Int) extends Nested
    final case class Other(value: Int) extends Source
  }

  sealed trait Target
  object Target {
    final case class Text(value: String) extends Target
    final case class Other(value: Int) extends Target
  }
}

object ConcreteSealedClass {

  sealed trait Source
  object Source {
    sealed class Parent(val value: Int) extends Source
    final case class Child(number: Int) extends Parent(number)
    final case class Other(value: Int) extends Source
  }

  sealed trait Target
  object Target {
    final case class Other(value: Int) extends Target
  }

  sealed trait BothSealed
  object BothSealed {
    sealed class Parent(val value: Int) extends BothSealed
    final case class Child(number: Int) extends Parent(number)
    final case class Other(value: Int) extends BothSealed
  }

  sealed trait SameShape
  object SameShape {
    final case class Child(number: Int) extends SameShape
    final case class Parent(value: Int) extends SameShape
    final case class Other(value: Int) extends SameShape
  }
}
