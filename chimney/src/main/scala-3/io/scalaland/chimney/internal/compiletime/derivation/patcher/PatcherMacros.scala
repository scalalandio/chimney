package io.scalaland.chimney.internal.compiletime.derivation.patcher

import io.scalaland.chimney.dsl.PatcherDefinition
import io.scalaland.chimney.Patcher
import io.scalaland.chimney.internal.compiletime.PlatformBridge
import io.scalaland.chimney.internal.runtime

import scala.quoted.{Expr, Quotes, Type}

final class PatcherMacros(q: Quotes) extends PlatformBridge(q) with Derivation with Gateway {

  import quotes.*, quotes.reflect.*

  def derivePatcherWithConfig[
      A: Type,
      Patch: Type,
      Overrides <: runtime.PatcherOverrides: Type,
      Flags <: runtime.PatcherFlags: Type,
      ImplicitScopeFlags <: runtime.PatcherFlags: Type
  ](
      pc: Expr[PatcherDefinition[A, Patch, Overrides, Flags]]
  ): Expr[Patcher[A, Patch]] =
    derivePatcher[A, Patch, Overrides, Flags, ImplicitScopeFlags](runtimeDataStore =
      flattenedRuntimeDataStore(pc)(pc => '{ $pc.runtimeData })
    )
}

object PatcherMacros {

  final def derivePatcherWithConfig[
      A: Type,
      Patch: Type,
      Overrides <: runtime.PatcherOverrides: Type,
      Flags <: runtime.PatcherFlags: Type,
      ImplicitScopeFlags <: runtime.PatcherFlags: Type
  ](pd: Expr[PatcherDefinition[A, Patch, Overrides, Flags]])(using q: Quotes): Expr[Patcher[A, Patch]] =
    new PatcherMacros(q).derivePatcherWithConfig[A, Patch, Overrides, Flags, ImplicitScopeFlags](pd)

  final def derivePatcherResultWithConfig[
      A: Type,
      Patch: Type,
      Overrides <: runtime.PatcherOverrides: Type,
      Flags <: runtime.PatcherFlags: Type,
      ImplicitScopeFlags <: runtime.PatcherFlags: Type
  ](
      obj: Expr[A],
      patch: Expr[Patch],
      pd: Expr[PatcherDefinition[A, Patch, Overrides, Flags]]
  )(using q: Quotes): Expr[A] = {
    val macros = new PatcherMacros(q)
    macros.derivePatcherResult[A, Patch, Overrides, Flags, ImplicitScopeFlags](
      obj,
      patch,
      macros.flattenedRuntimeDataStore(pd)(pd => '{ $pd.runtimeData })
    )
  }
}
