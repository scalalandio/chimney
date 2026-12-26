package io.scalaland.chimney

import io.scalaland.chimney.dsl.*
import io.scalaland.chimney.fixtures.wide.*

/** This module's tests are compiled with `-Xmacro-settings:chimney.partialFieldsPerMethod=7`, so a product with 30
  * partial fields is evaluated in 5 local defs (7, 7, 7, 7 and 2 fields) instead of the default single flat method.
  */
class PartialFieldsPerMethodSpec extends ChimneySpec {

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

  private def transform(failing: Set[Int], failFast: Boolean) =
    parsedFieldsIn(Wide30Strings(failingAt(failing) _).transformIntoPartial[Wide30Ints](failFast = failFast))

  test("partial fields are evaluated in local defs of the configured number of fields") {
    getClass.getDeclaredMethods.count(_.getName.startsWith("chunk")) ==> 5
  }

  test("transform a product with 30 partial fields") {
    transform(Set.empty, failFast = false)._1.asOption ==> Some(Wide30Ints(identity[Int] _))
  }

  test("stop at a failed field that is the last one of a group of evaluated fields in the fail-fast mode") {
    val (result, parsed) = transform(Set(7, 20), failFast = true)
    result.asErrorPathMessageStrings ==> List("f7" -> "empty value")
    parsed ==> 7
  }

  test("stop at a failed field that is the first one of a group of evaluated fields in the fail-fast mode") {
    val (result, parsed) = transform(Set(8, 20), failFast = true)
    result.asErrorPathMessageStrings ==> List("f8" -> "empty value")
    parsed ==> 8
  }

  test("return the error of the last field in the fail-fast mode when only the last field fails") {
    val (result, parsed) = transform(Set(30), failFast = true)
    result.asErrorPathMessageStrings ==> List("f30" -> "empty value")
    parsed ==> 30
  }

  test("accumulate errors of failed fields around the boundaries of groups of evaluated fields in field order") {
    val failing = List(1, 7, 8, 14, 15, 28, 29, 30)
    val (result, parsed) = transform(failing.toSet, failFast = false)
    result.asErrorPathMessageStrings ==> failing.map(i => s"f$i" -> "empty value")
    parsed ==> 30
  }
}
