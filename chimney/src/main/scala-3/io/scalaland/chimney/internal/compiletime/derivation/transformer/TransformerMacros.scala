package io.scalaland.chimney.internal.compiletime.derivation.transformer

import io.scalaland.chimney.dsl.{PartialTransformerDefinition, TransformerDefinition}
import io.scalaland.chimney.{PartialTransformer, Transformer}
import io.scalaland.chimney.internal.compiletime.PlatformBridge
import io.scalaland.chimney.internal.runtime
import io.scalaland.chimney.partial

import scala.quoted.{Expr, Quotes, Type}

final class TransformerMacros(q: Quotes) extends PlatformBridge(q) with Derivation with Gateway {

  import quotes.*, quotes.reflect.*

  def deriveTotalTransformerWithConfig[
      From: Type,
      To: Type,
      Overrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      td: Expr[TransformerDefinition[From, To, Overrides, Flags]]
  ): Expr[Transformer[From, To]] =
    deriveTotalTransformer[From, To, Overrides, Flags, ImplicitScopeFlags](runtimeDataStore =
      flattenedRuntimeDataStore(td)(td => '{ $td.runtimeData })
    )

  def deriveTotalTransformerWithDefaults[
      From: Type,
      To: Type
  ]: Expr[Transformer[From, To]] = resolveImplicitScopeConfigAndMuteUnusedWarnings { implicitScopeFlagsType =>
    import implicitScopeFlagsType.Underlying as ImplicitScopeFlags
    deriveTotalTransformer[
      From,
      To,
      runtime.TransformerOverrides.Empty,
      runtime.TransformerFlags.Default,
      ImplicitScopeFlags
    ](runtimeDataStore = ChimneyExpr.RuntimeDataStore.empty)
  }

  def derivePartialTransformerWithDefaults[
      From: Type,
      To: Type
  ]: Expr[PartialTransformer[From, To]] = resolveImplicitScopeConfigAndMuteUnusedWarnings { implicitScopeFlagsType =>
    import implicitScopeFlagsType.Underlying as ImplicitScopeFlags
    derivePartialTransformer[
      From,
      To,
      runtime.TransformerOverrides.Empty,
      runtime.TransformerFlags.Default,
      ImplicitScopeFlags
    ](runtimeDataStore = ChimneyExpr.RuntimeDataStore.empty)
  }

  def derivePartialTransformerWithConfig[
      From: Type,
      To: Type,
      Overrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      td: Expr[PartialTransformerDefinition[From, To, Overrides, Flags]]
  ): Expr[PartialTransformer[From, To]] =
    derivePartialTransformer[From, To, Overrides, Flags, ImplicitScopeFlags](runtimeDataStore =
      flattenedRuntimeDataStore(td)(td => '{ $td.runtimeData })
    )

  def resolveOverridesAndFlagsTypes(td: Expr[?]): (Type[?], Type[?]) =
    resolveOverridesAndFlags(td.asTerm)
      .map { case (overrides, flags) => (overrides.Underlying, flags.Underlying) }
      .getOrElse(
        report.errorAndAbort(
          s"Could not resolve Overrides and Flags type arguments from: ${td.asTerm.tpe.show}"
        )
      )

  private def resolveImplicitScopeConfigAndMuteUnusedWarnings[A: Type](
      useImplicitScopeFlags: ??<:[runtime.TransformerFlags] => Expr[A]
  ): Expr[A] = {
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

    prependSuppressUnused(List(Expr.suppressUnused(implicitScopeConfig)))(
      useImplicitScopeFlags(implicitScopeFlagsType)
    )
  }
}

object TransformerMacros {

  final def deriveTotalTransformerWithDefaults[
      From: Type,
      To: Type
  ](using quotes: Quotes): Expr[Transformer[From, To]] =
    new TransformerMacros(quotes).deriveTotalTransformerWithDefaults[From, To]

  final def deriveTotalTransformerWithConfig[
      From: Type,
      To: Type,
      Overrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      td: Expr[TransformerDefinition[From, To, Overrides, Flags]]
  )(using quotes: Quotes): Expr[Transformer[From, To]] = {
    val macros = new TransformerMacros(quotes)
    val (overridesType, flagsType) = macros.resolveOverridesAndFlagsTypes(td)
    ((overridesType, flagsType): @unchecked) match {
      case ('[type o <: runtime.TransformerOverrides; o], '[type f <: runtime.TransformerFlags; f]) =>
        macros
          .deriveTotalTransformerWithConfig[
            From,
            To,
            o,
            f,
            ImplicitScopeFlags
          ](
            td.asInstanceOf[Expr[
              TransformerDefinition[From, To, o, f]
            ]]
          )
    }
  }

  final def deriveTotalTransformerResultWithConfig[
      From: Type,
      To: Type,
      Overrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](source: Expr[From], td: Expr[TransformerDefinition[From, To, Overrides, Flags]])(using quotes: Quotes): Expr[To] = {
    val macros = new TransformerMacros(quotes)
    val (overridesType, flagsType) = macros.resolveOverridesAndFlagsTypes(td)
    ((overridesType, flagsType): @unchecked) match {
      case ('[type o <: runtime.TransformerOverrides; o], '[type f <: runtime.TransformerFlags; f]) =>
        val typedTd = td.asInstanceOf[Expr[
          TransformerDefinition[From, To, o, f]
        ]]
        macros.deriveTotalTransformationResult[
          From,
          To,
          o,
          f,
          ImplicitScopeFlags
        ](
          source,
          macros.flattenedRuntimeDataStore(typedTd)(td => '{ $td.runtimeData })
        )
    }
  }

  final def derivePartialTransformerWithDefaults[
      From: Type,
      To: Type
  ](using quotes: Quotes): Expr[PartialTransformer[From, To]] =
    new TransformerMacros(quotes).derivePartialTransformerWithDefaults[From, To]

  final def derivePartialTransformerWithConfig[
      From: Type,
      To: Type,
      Overrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      td: Expr[PartialTransformerDefinition[From, To, Overrides, Flags]]
  )(using quotes: Quotes): Expr[PartialTransformer[From, To]] = {
    val macros = new TransformerMacros(quotes)
    val (overridesType, flagsType) = macros.resolveOverridesAndFlagsTypes(td)
    ((overridesType, flagsType): @unchecked) match {
      case ('[type o <: runtime.TransformerOverrides; o], '[type f <: runtime.TransformerFlags; f]) =>
        macros
          .derivePartialTransformerWithConfig[
            From,
            To,
            o,
            f,
            ImplicitScopeFlags
          ](
            td.asInstanceOf[Expr[
              PartialTransformerDefinition[From, To, o, f]
            ]]
          )
    }
  }

  final def derivePartialTransformerResultWithConfig[
      From: Type,
      To: Type,
      Overrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](source: Expr[From], td: Expr[PartialTransformerDefinition[From, To, Overrides, Flags]], failFast: Boolean)(using
      quotes: Quotes
  ): Expr[partial.Result[To]] = {
    val macros = new TransformerMacros(quotes)
    val (overridesType, flagsType) = macros.resolveOverridesAndFlagsTypes(td)
    ((overridesType, flagsType): @unchecked) match {
      case ('[type o <: runtime.TransformerOverrides; o], '[type f <: runtime.TransformerFlags; f]) =>
        val typedTd = td.asInstanceOf[Expr[
          PartialTransformerDefinition[From, To, o, f]
        ]]
        macros.derivePartialTransformationResult[
          From,
          To,
          o,
          f,
          ImplicitScopeFlags
        ](
          source,
          Expr(failFast),
          macros.flattenedRuntimeDataStore(typedTd)(td => '{ $td.runtimeData })
        )
    }
  }
}
