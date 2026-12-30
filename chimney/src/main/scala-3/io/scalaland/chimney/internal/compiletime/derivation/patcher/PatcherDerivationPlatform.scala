package io.scalaland.chimney.internal.compiletime.derivation.patcher

import io.scalaland.chimney.dsl.{PatcherDefinition, PatcherUsing}
import io.scalaland.chimney.Patcher
import io.scalaland.chimney.internal.compiletime.derivation.DerivationPlatform
import io.scalaland.chimney.internal.runtime

import scala.annotation.unused
import scala.quoted.{Expr, Type}

/** The Scala 3 implementation of the derivations of [[PatcherMacros]] configured by the DSL. */
private[compiletime] trait PatcherDerivationPlatform {
  this: hearth.MacroCommonsScala3 & Derivation & Gateway & DerivationPlatform =>

  import quotes.*

  def derivePatcherWithConfig[
      A: Type,
      Patch: Type,
      Overrides <: runtime.PatcherOverrides: Type,
      Flags <: runtime.PatcherFlags: Type,
      ImplicitScopeFlags <: runtime.PatcherFlags: Type
  ](
      pd: Expr[PatcherDefinition[A, Patch, Overrides, Flags]],
      @unused pc: Expr[io.scalaland.chimney.dsl.PatcherConfiguration[ImplicitScopeFlags]]
  ): Expr[Patcher[A, Patch]] =
    derivePatcher[A, Patch, Overrides, Flags, ImplicitScopeFlags](runtimeDataStore =
      flattenedRuntimeDataStore(pd)(pd => '{ $pd.runtimeData })
    )

  def derivePatchWithConfig[
      A: Type,
      Patch: Type,
      Overrides <: runtime.PatcherOverrides: Type,
      Flags <: runtime.PatcherFlags: Type,
      ImplicitScopeFlags <: runtime.PatcherFlags: Type
  ](
      pu: Expr[PatcherUsing[A, Patch, Overrides, Flags]],
      @unused pc: Expr[io.scalaland.chimney.dsl.PatcherConfiguration[ImplicitScopeFlags]]
  ): Expr[A] = {
    val pd = '{ $pu.pd }
    derivePatcherResult[A, Patch, Overrides, Flags, ImplicitScopeFlags](
      '{ $pu.obj },
      '{ $pu.objPatch },
      flattenedRuntimeDataStore(pd)(pd => '{ $pd.runtimeData })
    )
  }
}
