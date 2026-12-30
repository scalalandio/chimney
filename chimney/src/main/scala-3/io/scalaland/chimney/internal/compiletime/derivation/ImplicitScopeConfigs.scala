package io.scalaland.chimney.internal.compiletime.derivation

import io.scalaland.chimney.internal.compiletime.ChimneyDefinitions
import io.scalaland.chimney.internal.runtime

/** The per-version part of the companions' `derive` (the shared [[transformer.TransformerCompanionMacros]] and
  * [[patcher.PatcherCompanionMacros]]): reads the flags of the `TransformerConfiguration`/`PatcherConfiguration` in
  * implicit scope, and marks that configuration as used in the generated code.
  */
private[compiletime] trait ImplicitScopeConfigs {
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
}
