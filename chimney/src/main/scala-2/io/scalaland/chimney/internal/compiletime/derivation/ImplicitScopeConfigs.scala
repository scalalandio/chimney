package io.scalaland.chimney.internal.compiletime.derivation

import io.scalaland.chimney.internal.compiletime.ChimneyDefinitions
import io.scalaland.chimney.internal.runtime

/** The per-version part of the companions' `derive` (the shared [[transformer.TransformerCompanionMacros]] and
  * [[patcher.PatcherCompanionMacros]]): reads the flags of the `TransformerConfiguration`/`PatcherConfiguration` in
  * implicit scope, and marks that configuration as used in the generated code.
  */
private[compiletime] trait ImplicitScopeConfigs {
  this: hearth.MacroCommonsScala2 & ChimneyDefinitions =>

  import c.universe.{internal as _, Transformer as _, *}

  protected def transformerImplicitScopeFlags: (??<:[runtime.TransformerFlags], Expr[Unit]) = {
    val implicitScopeConfig = {
      val transformerConfigurationType =
        c.WeakTypeTag[io.scalaland.chimney.dsl.TransformerConfiguration[? <: runtime.TransformerFlags]](
          c.typecheck(
            tree = tq"${typeOf[io.scalaland.chimney.dsl.TransformerConfiguration[? <: runtime.TransformerFlags]]}",
            silent = true,
            mode = c.TYPEmode,
            withImplicitViewsDisabled = true,
            withMacrosDisabled = false
          ).tpe
        )

      Expr.summonImplicit(transformerConfigurationType).toOption.getOrElse {
        // $COVERAGE-OFF$should never happen unless someone mess around with type-level representation
        reportError("Can't locate implicit TransformerConfiguration!")
        // $COVERAGE-ON$
      }
    }
    val implicitScopeFlagsType = c
      .WeakTypeTag[runtime.TransformerFlags](implicitScopeConfig.tpe.tpe.typeArgs.head)
      .as_??<:[runtime.TransformerFlags]

    (implicitScopeFlagsType, Expr.suppressUnused(implicitScopeConfig))
  }

  protected def patcherImplicitScopeFlags: (??<:[runtime.PatcherFlags], Expr[Unit]) = {
    val implicitScopeConfig = {
      val patcherConfigurationType =
        c.WeakTypeTag[io.scalaland.chimney.dsl.PatcherConfiguration[? <: runtime.PatcherFlags]](
          c.typecheck(
            tree = tq"${typeOf[io.scalaland.chimney.dsl.PatcherConfiguration[? <: runtime.PatcherFlags]]}",
            silent = true,
            mode = c.TYPEmode,
            withImplicitViewsDisabled = true,
            withMacrosDisabled = false
          ).tpe
        )

      Expr.summonImplicit(patcherConfigurationType).toOption.getOrElse {
        // $COVERAGE-OFF$should never happen unless someone mess around with type-level representation
        reportError("Can't locate implicit PatcherConfiguration!")
        // $COVERAGE-ON$
      }
    }
    val implicitScopeFlagsType = c
      .WeakTypeTag[runtime.PatcherFlags](implicitScopeConfig.tpe.tpe.typeArgs.head)
      .as_??<:[runtime.PatcherFlags]

    (implicitScopeFlagsType, Expr.suppressUnused(implicitScopeConfig))
  }

  protected def withImplicitScopeConfigUsage[A: Type](implicitScopeConfigUsage: Expr[Unit], body: Expr[A]): Expr[A] =
    c.Expr[A](q"{ $implicitScopeConfigUsage; $body }")
}
