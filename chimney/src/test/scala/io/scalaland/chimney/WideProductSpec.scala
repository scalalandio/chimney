package io.scalaland.chimney

import io.scalaland.chimney.dsl.*
import io.scalaland.chimney.fixtures.wide.*

/** Products with 30 and 100 fields: their derived code has to stay under the JVM's 64 KiB method size limit, so this
  * spec fails to compile if the code generated per field grows too much.
  */
class WideProductSpec extends ChimneySpec {

  implicit private val intToLong: Transformer[Int, Long] = (int: Int) => int.toLong + 1000L

  private var parsedFields = 0
  implicit private val parseInt: PartialTransformer[String, Int] = PartialTransformer { (str: String) =>
    parsedFields += 1
    partial.Result.fromOption(str.toIntOption)
  }

  private def parsedFieldsIn[A](thunk: => A): (A, Int) = {
    parsedFields = 0
    val result = thunk
    result -> parsedFields
  }

  private def failingAt(failing: Set[Int])(i: Int): String = if (failing(i)) s"not a number $i" else i.toString

  test("transform a product with 30 total fields") {
    Wide30Ints(identity[Int] _).transformInto[Wide30Longs] ==> Wide30Longs((i: Int) => i + 1000L)
  }

  test("transform a product with 100 total fields") {
    Wide100Ints(identity[Int] _).transformInto[Wide100Longs] ==> Wide100Longs((i: Int) => i + 1000L)
  }

  test("transform a product with 30 partial fields") {
    val (result, parsed) = parsedFieldsIn(Wide30Strings((i: Int) => i.toString).transformIntoPartial[Wide30Ints])
    result.asOption ==> Some(Wide30Ints(identity[Int] _))
    parsed ==> 30
  }

  test("transform a product with 100 partial fields") {
    val (result, parsed) = parsedFieldsIn(Wide100Strings((i: Int) => i.toString).transformIntoPartial[Wide100Ints])
    result.asOption ==> Some(Wide100Ints(identity[Int] _))
    parsed ==> 100
  }

  test("accumulate the errors of all 100 partial fields in the order of fields") {
    val (result, parsed) =
      parsedFieldsIn(Wide100Strings((i: Int) => s"not a number $i").transformIntoPartial[Wide100Ints])
    result.asErrorPathMessageStrings ==> (1 to 100).map(i => s"f$i" -> "empty value")
    parsed ==> 100
  }

  test("accumulate errors of failed fields evaluating all fields") {
    val (result, parsed) =
      parsedFieldsIn(Wide100Strings(failingAt(Set(2, 50, 100)) _).transformIntoPartial[Wide100Ints](failFast = false))
    result.asErrorPathMessageStrings ==> List("f2" -> "empty value", "f50" -> "empty value", "f100" -> "empty value")
    parsed ==> 100
  }

  test("stop at the first failed field in the fail-fast mode, without evaluating the next fields") {
    val (result, parsed) =
      parsedFieldsIn(Wide100Strings(failingAt(Set(2, 50, 100)) _).transformIntoPartial[Wide100Ints](failFast = true))
    result.asErrorPathMessageStrings ==> List("f2" -> "empty value")
    parsed ==> 2
  }

  test("return the error of the last field in the fail-fast mode when only the last field fails") {
    val (result, parsed) =
      parsedFieldsIn(Wide30Strings(failingAt(Set(30)) _).transformIntoPartial[Wide30Ints](failFast = true))
    result.asErrorPathMessageStrings ==> List("f30" -> "empty value")
    parsed ==> 30
  }

  test("stop at a failed field that is the last one of a group of evaluated fields in the fail-fast mode") {
    val (result, parsed) =
      parsedFieldsIn(Wide100Strings(failingAt(Set(32, 70)) _).transformIntoPartial[Wide100Ints](failFast = true))
    result.asErrorPathMessageStrings ==> List("f32" -> "empty value")
    parsed ==> 32
  }

  test("stop at a failed field that is the first one of a group of evaluated fields in the fail-fast mode") {
    val (result, parsed) =
      parsedFieldsIn(Wide100Strings(failingAt(Set(33, 70)) _).transformIntoPartial[Wide100Ints](failFast = true))
    result.asErrorPathMessageStrings ==> List("f33" -> "empty value")
    parsed ==> 33
  }

  test("return the error of the last of 100 fields in the fail-fast mode when only the last field fails") {
    val (result, parsed) =
      parsedFieldsIn(Wide100Strings(failingAt(Set(100)) _).transformIntoPartial[Wide100Ints](failFast = true))
    result.asErrorPathMessageStrings ==> List("f100" -> "empty value")
    parsed ==> 100
  }

  test("accumulate errors of failed fields around the boundaries of groups of evaluated fields in field order") {
    val (result, parsed) = parsedFieldsIn(
      Wide100Strings(failingAt(Set(1, 32, 33, 64, 65, 96, 97, 100)) _)
        .transformIntoPartial[Wide100Ints](failFast = false)
    )
    result.asErrorPathMessageStrings ==> List(1, 32, 33, 64, 65, 96, 97, 100).map(i => s"f$i" -> "empty value")
    parsed ==> 100
  }
}
