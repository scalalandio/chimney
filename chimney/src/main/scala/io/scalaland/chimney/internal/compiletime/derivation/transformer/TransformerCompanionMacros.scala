package io.scalaland.chimney.internal.compiletime.derivation.transformer

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions
import io.scalaland.chimney.{Codec, Iso, PartialTransformer, Transformer}
import io.scalaland.chimney.internal.compiletime.derivation.ImplicitScopeConfigs
import io.scalaland.chimney.internal.runtime

/** Macros of the companions' `derive` (`Transformer.derive`, `PartialTransformer.derive`, `Iso.derive`,
  * `Codec.derive`): derivation with the default overrides and flags, and the flags of the implicit scope.
  */
@CrossMacroBundle
private[chimney] trait TransformerCompanionMacros {
  this: MacroCommons & StdExtensions & Derivation & Gateway & ImplicitScopeConfigs =>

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

  /** Implemented per Scala version by [[ImplicitScopeConfigs]]. */
  protected def withImplicitScopeConfigUsage[A: Type](implicitScopeConfigUsage: Expr[Unit], body: Expr[A]): Expr[A]

  /** Implemented per Scala version by [[ImplicitScopeConfigs]]. */
  protected def transformerImplicitScopeFlags: (??<:[runtime.TransformerFlags], Expr[Unit])
}
