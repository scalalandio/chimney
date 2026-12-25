package io.scalaland.chimney

import io.scalaland.chimney.dsl.*

object TransformerInlineDefChainSpec {

  case class Source(a: Int)
  case class Target(a: Int, b: Long, c: String = "default")

  inline def intoWithConst(source: Source, inline b: Long): Target =
    source.into[Target].withFieldConst(_.b, b).enableDefaultValues.transform

  inline def defineWithConst(inline b: Long, c: String): Transformer[Source, Target] =
    Transformer.define[Source, Target].withFieldConst(_.b, b).withFieldConst(_.c, c).buildTransformer
}

class TransformerInlineDefChainSpec extends ChimneySpec {

  import TransformerInlineDefChainSpec.*

  test("values passed to modifiers inside an inline def are evaluated once") {
    var evaluations = 0
    def next(): Long = { evaluations += 1; evaluations.toLong }
    intoWithConst(Source(1), next()) ==> Target(1, 1L)
    evaluations ==> 1
  }

  test("values passed to modifiers of a definition inside an inline def are evaluated once") {
    var evaluations = 0
    def next(): Long = { evaluations += 1; evaluations.toLong }
    var strings = 0
    def string(): String = { strings += 1; s"s$strings" }
    val transformer = defineWithConst(next(), string())
    transformer.transform(Source(1)) ==> Target(1, 1L, "s1")
    transformer.transform(Source(2)) ==> Target(2, 1L, "s1")
    evaluations ==> 1
    strings ==> 1
  }
}
