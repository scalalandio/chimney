package io.scalaland.chimney.internal.compiletime.derivation.transformer

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions
import io.scalaland.chimney.{dsl, partial, Codec, Iso, PartialTransformer, Transformer}
import io.scalaland.chimney.internal.compiletime.derivation.DerivationPlatform
import io.scalaland.chimney.internal.runtime

/** Derivation macros: the companions' `derive` (default overrides and flags) and the DSL's `transform`/`build*`/`patch`
  * (configured by the DSL value). The latter are implemented per Scala version by [[TransformerDerivationPlatform]].
  */
@CrossMacroBundle
private[chimney] trait TransformerMacros {
  this: MacroCommons & StdExtensions & Derivation & Gateway & DerivationPlatform & TransformerDerivationPlatform =>

  import ChimneyType.Implicits.*

  private type NoOverrides = runtime.TransformerOverrides.Empty
  private type DefaultFlags = runtime.TransformerFlags.Default
  implicit private lazy val noOverrides: Type[NoOverrides] = ChimneyType.TransformerOverrides.Empty
  implicit private lazy val defaultFlags: Type[DefaultFlags] = ChimneyType.TransformerFlags.Default

  def deriveTotalTransformerWithDefaults[From: Type, To: Type]: Expr[Transformer[From, To]] = {
    val (implicitScopeFlagsType, implicitScopeConfigUsage) = this.transformerImplicitScopeFlags
    import implicitScopeFlagsType.Underlying as ImplicitScopeFlags
    this.withImplicitScopeConfigUsage(
      implicitScopeConfigUsage,
      deriveTotalTransformer[From, To, NoOverrides, DefaultFlags, ImplicitScopeFlags](
        ChimneyExpr.RuntimeDataStore.empty
      )
    )
  }

  def derivePartialTransformerWithDefaults[From: Type, To: Type]: Expr[PartialTransformer[From, To]] = {
    val (implicitScopeFlagsType, implicitScopeConfigUsage) = this.transformerImplicitScopeFlags
    import implicitScopeFlagsType.Underlying as ImplicitScopeFlags
    this.withImplicitScopeConfigUsage(
      implicitScopeConfigUsage,
      derivePartialTransformer[From, To, NoOverrides, DefaultFlags, ImplicitScopeFlags](
        ChimneyExpr.RuntimeDataStore.empty
      )
    )
  }

  def deriveIsoWithDefaults[First: Type, Second: Type]: Expr[Iso[First, Second]] = {
    implicit val isoType: Type[Iso[First, Second]] = Type.of[Iso[First, Second]]
    val (implicitScopeFlagsType, implicitScopeConfigUsage) = this.transformerImplicitScopeFlags
    import implicitScopeFlagsType.Underlying as ImplicitScopeFlags
    val first = deriveTotalTransformer[First, Second, NoOverrides, DefaultFlags, ImplicitScopeFlags](
      ChimneyExpr.RuntimeDataStore.empty
    )
    val second = deriveTotalTransformer[Second, First, NoOverrides, DefaultFlags, ImplicitScopeFlags](
      ChimneyExpr.RuntimeDataStore.empty
    )
    this.withImplicitScopeConfigUsage(
      implicitScopeConfigUsage,
      Expr.quote(Iso[First, Second](first = Expr.splice(first), second = Expr.splice(second)))
    )
  }

  def deriveCodecWithDefaults[Domain: Type, Dto: Type]: Expr[Codec[Domain, Dto]] = {
    implicit val codecType: Type[Codec[Domain, Dto]] = Type.of[Codec[Domain, Dto]]
    val (implicitScopeFlagsType, implicitScopeConfigUsage) = this.transformerImplicitScopeFlags
    import implicitScopeFlagsType.Underlying as ImplicitScopeFlags
    val encode = deriveTotalTransformer[Domain, Dto, NoOverrides, DefaultFlags, ImplicitScopeFlags](
      ChimneyExpr.RuntimeDataStore.empty
    )
    val decode = derivePartialTransformer[Dto, Domain, NoOverrides, DefaultFlags, ImplicitScopeFlags](
      ChimneyExpr.RuntimeDataStore.empty
    )
    this.withImplicitScopeConfigUsage(
      implicitScopeConfigUsage,
      Expr.quote(Codec[Domain, Dto](encode = Expr.splice(encode), decode = Expr.splice(decode)))
    )
  }

  /** Implemented per Scala version by [[DerivationPlatform]]. */
  protected def withImplicitScopeConfigUsage[A: Type](implicitScopeConfigUsage: Expr[Unit], body: Expr[A]): Expr[A]

  /** Implemented per Scala version by [[DerivationPlatform]]. */
  protected def transformerImplicitScopeFlags: (??<:[runtime.TransformerFlags], Expr[Unit])

  def deriveTotalTransformationWithConfig[
      From: Type,
      To: Type,
      Overrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      ti: Expr[dsl.TransformerInto[From, To, Overrides, Flags]],
      tc: Expr[dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[To]

  def deriveTotalTransformerWithConfig[
      From: Type,
      To: Type,
      Overrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      td: Expr[dsl.TransformerDefinition[From, To, Overrides, Flags]],
      tc: Expr[dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[Transformer[From, To]]

  def derivePartialTransformationWithConfig[
      From: Type,
      To: Type,
      Overrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      pti: Expr[dsl.PartialTransformerInto[From, To, Overrides, Flags]],
      tc: Expr[dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[partial.Result[To]]

  def derivePartialTransformationWithConfigFailFast[
      From: Type,
      To: Type,
      Overrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      pti: Expr[dsl.PartialTransformerInto[From, To, Overrides, Flags]],
      tc: Expr[dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[partial.Result[To]]

  def derivePartialTransformerWithConfig[
      From: Type,
      To: Type,
      Overrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      td: Expr[dsl.PartialTransformerDefinition[From, To, Overrides, Flags]],
      tc: Expr[dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[PartialTransformer[From, To]]

  def deriveIsoWithConfig[
      First: Type,
      Second: Type,
      FirstOverrides <: runtime.TransformerOverrides: Type,
      SecondOverrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      id: Expr[dsl.IsoDefinition[First, Second, FirstOverrides, SecondOverrides, Flags]],
      tc: Expr[dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[Iso[First, Second]]

  def deriveCodecWithConfig[
      Domain: Type,
      Dto: Type,
      EncodeOverrides <: runtime.TransformerOverrides: Type,
      DecodeOverrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      cd: Expr[dsl.CodecDefinition[Domain, Dto, EncodeOverrides, DecodeOverrides, Flags]],
      tc: Expr[dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[Codec[Domain, Dto]]
}
