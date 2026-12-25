package io.scalaland.chimney.internal.compiletime

import io.scalaland.chimney.dsl.TransformerDefinitionCommons
import io.scalaland.chimney.internal.runtime

import scala.quoted.{Quotes, Varargs}

/** Scala 3 entrypoint of the macro cake: concrete macro classes extend this class. */
abstract private[compiletime] class PlatformBridge(q: Quotes)
    extends hearth.MacroCommonsScala3(using q)
    with ChimneyDefinitions {

  import quotes.reflect.*

  /** The `RuntimeDataStore` of a DSL value: built from the values passed to the modifiers of its chain when we can see
    * them (see [[analyzeRuntimeDataChain]]), read with `runtimeDataAccess` otherwise.
    */
  def flattenedRuntimeDataStore[D: Type](prefix: Expr[D])(
      runtimeDataAccess: Expr[D] => Expr[TransformerDefinitionCommons.RuntimeDataStore]
  ): Expr[TransformerDefinitionCommons.RuntimeDataStore] = {
    def values(data: List[UntypedExpr]): Expr[Seq[Any]] = Varargs(data.map(_.asExprOf[Any]))
    analyzeRuntimeDataChain(prefix.asTerm) match {
      case RuntimeDataChain.EmptyBase(data, _) if data.nonEmpty =>
        '{ runtime.RuntimeDataStore.wrap(${ values(data) }.toArray[Any]) }
      case _: RuntimeDataChain.EmptyBase =>
        '{ runtime.RuntimeDataStore.empty }
      case RuntimeDataChain.OpaqueBase(base, data) if data.nonEmpty =>
        val baseRuntimeData =
          Select.unique(base, "runtimeData").asExprOf[TransformerDefinitionCommons.RuntimeDataStore]
        '{ $baseRuntimeData.prependedAll(${ values(data) }.toArray[Any]) }
      case _ =>
        runtimeDataAccess(prefix)
    }
  }
}
