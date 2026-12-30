package io.scalaland.chimney.internal.compiletime.derivation.patcher

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions
import io.scalaland.chimney.Patcher
import io.scalaland.chimney.internal.compiletime.derivation.ImplicitScopeConfigs
import io.scalaland.chimney.internal.runtime

/** Macro of `Patcher.derive`: derivation with the default overrides and flags, and the flags of the implicit scope. */
@CrossMacroBundle
private[chimney] trait PatcherCompanionMacros {
  this: MacroCommons & StdExtensions & Derivation & Gateway & ImplicitScopeConfigs =>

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

  /** Implemented per Scala version by [[ImplicitScopeConfigs]]. */
  protected def withImplicitScopeConfigUsage[A: Type](implicitScopeConfigUsage: Expr[Unit], body: Expr[A]): Expr[A]

  /** Implemented per Scala version by [[ImplicitScopeConfigs]]. */
  protected def patcherImplicitScopeFlags: (??<:[runtime.PatcherFlags], Expr[Unit])
}
