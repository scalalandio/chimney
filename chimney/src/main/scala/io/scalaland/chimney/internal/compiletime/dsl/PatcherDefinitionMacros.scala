package io.scalaland.chimney.internal.compiletime.dsl

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions
import io.scalaland.chimney.dsl.*
import io.scalaland.chimney.internal.compiletime.ChimneyDefinitions
import io.scalaland.chimney.internal.runtime
import io.scalaland.chimney.internal.runtime.{PatcherFlags, PatcherOverrides, Path}

import scala.annotation.unused

@CrossMacroBundle
private[chimney] trait PatcherDefinitionMacros { this: MacroCommons & StdExtensions & ChimneyDefinitions & DslMacros =>

  def withPatchedValueFlag[
      A: Type,
      Patch: Type,
      Overrides <: PatcherOverrides: Type,
      Flags <: PatcherFlags: Type,
      T: Type
  ](
      pd: Expr[PatcherDefinition[A, Patch, Overrides, Flags]],
      selectorObj: Expr[Any]
  ): Expr[PatcherPatchedValueFlagsDsl.OfPatcherDefinition[A, Patch, Overrides, Flags, ? <: Path]] =
    patcherDefinitionWithPatchedValueFlag[A, Patch, Overrides, Flags](pd, selectorObj).value
      .asInstanceOf[Expr[PatcherPatchedValueFlagsDsl.OfPatcherDefinition[A, Patch, Overrides, Flags, ? <: Path]]]

  def withFieldIgnored[A: Type, Patch: Type, Overrides <: PatcherOverrides: Type, Flags <: PatcherFlags: Type, T: Type](
      pd: Expr[runtime.WithRuntimeDataStore],
      selectorPatch: Expr[Any]
  ): Expr[PatcherDefinition[A, Patch, ? <: PatcherOverrides, Flags]] =
    PatcherDefinitionDsl
      .withFieldIgnored[A, Patch, Overrides, Flags](pd, selectorPatch)
      .value
      .asInstanceOf[Expr[PatcherDefinition[A, Patch, ? <: PatcherOverrides, Flags]]]

  def withFieldComputedFrom[
      A: Type,
      Patch: Type,
      Overrides <: PatcherOverrides: Type,
      Flags <: PatcherFlags: Type,
      S: Type,
      T: Type,
      U: Type
  ](pd: Expr[runtime.WithRuntimeDataStore], selectorPatch: Expr[Any])(
      selectorObj: Expr[Any],
      f: Expr[Any]
  )(@unused ev: Expr[U <:< T]): Expr[PatcherDefinition[A, Patch, ? <: PatcherOverrides, Flags]] =
    PatcherDefinitionDsl
      .withFieldComputedFrom[A, Patch, Overrides, Flags](pd, selectorPatch, selectorObj, f)
      .value
      .asInstanceOf[Expr[PatcherDefinition[A, Patch, ? <: PatcherOverrides, Flags]]]

  def withFieldComputed[
      A: Type,
      Patch: Type,
      Overrides <: PatcherOverrides: Type,
      Flags <: PatcherFlags: Type,
      T: Type,
      U: Type
  ](pd: Expr[runtime.WithRuntimeDataStore], selectorObj: Expr[Any], f: Expr[Any])(
      @unused ev: Expr[U <:< T]
  ): Expr[PatcherDefinition[A, Patch, ? <: PatcherOverrides, Flags]] =
    PatcherDefinitionDsl
      .withFieldComputed[A, Patch, Overrides, Flags](pd, selectorObj, f)
      .value
      .asInstanceOf[Expr[PatcherDefinition[A, Patch, ? <: PatcherOverrides, Flags]]]

  def withFieldConst[
      A: Type,
      Patch: Type,
      Overrides <: PatcherOverrides: Type,
      Flags <: PatcherFlags: Type,
      T: Type,
      U: Type
  ](pd: Expr[runtime.WithRuntimeDataStore], selectorObj: Expr[Any], value: Expr[Any])(
      @unused ev: Expr[U <:< T]
  ): Expr[PatcherDefinition[A, Patch, ? <: PatcherOverrides, Flags]] =
    PatcherDefinitionDsl
      .withFieldConst[A, Patch, Overrides, Flags](pd, selectorObj, value)
      .value
      .asInstanceOf[Expr[PatcherDefinition[A, Patch, ? <: PatcherOverrides, Flags]]]
}
