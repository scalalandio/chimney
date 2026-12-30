package io.scalaland.chimney.internal.compiletime.derivation.patcher

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions
import io.scalaland.chimney.{dsl, Patcher}
import io.scalaland.chimney.internal.compiletime.derivation.DerivationPlatform
import io.scalaland.chimney.internal.runtime

/** Derivation macros: the companions' `derive` (default overrides and flags) and the DSL's `transform`/`build*`/`patch`
  * (configured by the DSL value). The latter are implemented per Scala version by [[PatcherDerivationPlatform]].
  */
@CrossMacroBundle
private[chimney] trait PatcherMacros {
  this: MacroCommons & StdExtensions & Derivation & Gateway & DerivationPlatform & PatcherDerivationPlatform =>

  import ChimneyType.Implicits.*

  private type NoOverrides = runtime.PatcherOverrides.Empty
  private type DefaultFlags = runtime.PatcherFlags.Default
  implicit private lazy val noOverrides: Type[NoOverrides] = ChimneyType.PatcherOverrides.Empty
  implicit private lazy val defaultFlags: Type[DefaultFlags] = ChimneyType.PatcherFlags.Default

  def derivePatcherWithDefaults[A: Type, Patch: Type]: Expr[Patcher[A, Patch]] = {
    val (implicitScopeFlagsType, implicitScopeConfigUsage) = this.patcherImplicitScopeFlags
    import implicitScopeFlagsType.Underlying as ImplicitScopeFlags
    this.withImplicitScopeConfigUsage(
      implicitScopeConfigUsage,
      derivePatcher[A, Patch, NoOverrides, DefaultFlags, ImplicitScopeFlags](ChimneyExpr.RuntimeDataStore.empty)
    )
  }

  /** Implemented per Scala version by [[DerivationPlatform]]. */
  protected def withImplicitScopeConfigUsage[A: Type](implicitScopeConfigUsage: Expr[Unit], body: Expr[A]): Expr[A]

  /** Implemented per Scala version by [[DerivationPlatform]]. */
  protected def patcherImplicitScopeFlags: (??<:[runtime.PatcherFlags], Expr[Unit])

  def derivePatcherWithConfig[
      A: Type,
      Patch: Type,
      Overrides <: runtime.PatcherOverrides: Type,
      Flags <: runtime.PatcherFlags: Type,
      ImplicitScopeFlags <: runtime.PatcherFlags: Type
  ](
      pd: Expr[dsl.PatcherDefinition[A, Patch, Overrides, Flags]],
      pc: Expr[dsl.PatcherConfiguration[ImplicitScopeFlags]]
  ): Expr[Patcher[A, Patch]]

  def derivePatchWithConfig[
      A: Type,
      Patch: Type,
      Overrides <: runtime.PatcherOverrides: Type,
      Flags <: runtime.PatcherFlags: Type,
      ImplicitScopeFlags <: runtime.PatcherFlags: Type
  ](
      pu: Expr[dsl.PatcherUsing[A, Patch, Overrides, Flags]],
      pc: Expr[dsl.PatcherConfiguration[ImplicitScopeFlags]]
  ): Expr[A]
}
