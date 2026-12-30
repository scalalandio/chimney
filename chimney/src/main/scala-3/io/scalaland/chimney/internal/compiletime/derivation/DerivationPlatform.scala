package io.scalaland.chimney.internal.compiletime.derivation

import io.scalaland.chimney.internal.compiletime.ChimneyDefinitions
import io.scalaland.chimney.dsl.TransformerDefinitionCommons
import io.scalaland.chimney.internal.runtime

import scala.quoted.Varargs

/** The per-version part shared by [[transformer.TransformerMacros]] and [[patcher.PatcherMacros]]: reads the flags of
  * the `TransformerConfiguration`/`PatcherConfiguration` in implicit scope, and marks that configuration as used in the
  * generated code.
  */
private[compiletime] trait DerivationPlatform {
  this: hearth.MacroCommonsScala3 & ChimneyDefinitions & GatewayCommons =>

  import quotes.*, quotes.reflect.*

  protected def transformerImplicitScopeFlags: (??<:[runtime.TransformerFlags], Expr[Unit]) = {
    val implicitScopeConfig = scala.quoted.Expr
      .summon[io.scalaland.chimney.dsl.TransformerConfiguration[? <: runtime.TransformerFlags]]
      .getOrElse {
        // $COVERAGE-OFF$should never happen unless someone mess around with type-level representation
        reportError("Can't locate implicit TransformerConfiguration!")
        // $COVERAGE-ON$
      }
    val implicitScopeFlagsType = implicitScopeConfig.asTerm.tpe.widen.typeArgs.head.asType
      .asInstanceOf[Type[runtime.TransformerFlags]]
      .as_??<:[runtime.TransformerFlags]

    (implicitScopeFlagsType, Expr.suppressUnused(implicitScopeConfig))
  }

  protected def patcherImplicitScopeFlags: (??<:[runtime.PatcherFlags], Expr[Unit]) = {
    val implicitScopeConfig = scala.quoted.Expr
      .summon[io.scalaland.chimney.dsl.PatcherConfiguration[? <: runtime.PatcherFlags]]
      .getOrElse {
        // $COVERAGE-OFF$should never happen unless someone mess around with type-level representation
        reportError("Can't locate implicit PatcherConfiguration!")
        // $COVERAGE-ON$
      }
    val implicitScopeFlagsType = implicitScopeConfig.asTerm.tpe.widen.typeArgs.head.asType
      .asInstanceOf[Type[runtime.PatcherFlags]]
      .as_??<:[runtime.PatcherFlags]

    (implicitScopeFlagsType, Expr.suppressUnused(implicitScopeConfig))
  }

  protected def withImplicitScopeConfigUsage[A: Type](implicitScopeConfigUsage: Expr[Unit], body: Expr[A]): Expr[A] =
    prependSuppressUnused(List(implicitScopeConfigUsage))(body)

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
