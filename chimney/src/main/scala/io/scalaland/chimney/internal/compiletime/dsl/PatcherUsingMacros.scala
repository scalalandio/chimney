package io.scalaland.chimney.internal.compiletime.dsl

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions
import io.scalaland.chimney.dsl.*
import io.scalaland.chimney.internal.compiletime.ChimneyDefinitions
import io.scalaland.chimney.internal.runtime
import io.scalaland.chimney.internal.runtime.{PatcherFlags, PatcherOverrides, Path}

import scala.annotation.unused

@CrossMacroBundle
private[chimney] trait PatcherUsingMacros { this: MacroCommons & StdExtensions & ChimneyDefinitions & DslMacros =>

  def withPatchedValueFlag[
      A: Type,
      Patch: Type,
      Overrides <: PatcherOverrides: Type,
      Flags <: PatcherFlags: Type,
      T: Type
  ](
      pu: Expr[PatcherUsing[A, Patch, Overrides, Flags]],
      selectorObj: Expr[Any]
  ): Expr[PatcherPatchedValueFlagsDsl.OfPatcherUsing[A, Patch, Overrides, Flags, ? <: Path]] =
    patcherUsingWithPatchedValueFlag[A, Patch, Overrides, Flags](pu, selectorObj).value
      .asInstanceOf[Expr[PatcherPatchedValueFlagsDsl.OfPatcherUsing[A, Patch, Overrides, Flags, ? <: Path]]]

  def withFieldIgnored[A: Type, Patch: Type, Overrides <: PatcherOverrides: Type, Flags <: PatcherFlags: Type, T: Type](
      pu: Expr[runtime.WithRuntimeDataStore],
      selectorPatch: Expr[Any]
  ): Expr[PatcherUsing[A, Patch, ? <: PatcherOverrides, Flags]] =
    PatcherUsingDsl
      .withFieldIgnored[A, Patch, Overrides, Flags](pu, selectorPatch)
      .value
      .asInstanceOf[Expr[PatcherUsing[A, Patch, ? <: PatcherOverrides, Flags]]]

  def withFieldComputedFrom[
      A: Type,
      Patch: Type,
      Overrides <: PatcherOverrides: Type,
      Flags <: PatcherFlags: Type,
      S: Type,
      T: Type,
      U: Type
  ](pu: Expr[runtime.WithRuntimeDataStore], selectorPatch: Expr[Any])(
      selectorObj: Expr[Any],
      f: Expr[Any]
  )(@unused ev: Expr[U <:< T]): Expr[PatcherUsing[A, Patch, ? <: PatcherOverrides, Flags]] =
    PatcherUsingDsl
      .withFieldComputedFrom[A, Patch, Overrides, Flags](pu, selectorPatch, selectorObj, f)
      .value
      .asInstanceOf[Expr[PatcherUsing[A, Patch, ? <: PatcherOverrides, Flags]]]

  def withFieldComputed[
      A: Type,
      Patch: Type,
      Overrides <: PatcherOverrides: Type,
      Flags <: PatcherFlags: Type,
      T: Type,
      U: Type
  ](pu: Expr[runtime.WithRuntimeDataStore], selectorObj: Expr[Any], f: Expr[Any])(
      @unused ev: Expr[U <:< T]
  ): Expr[PatcherUsing[A, Patch, ? <: PatcherOverrides, Flags]] =
    PatcherUsingDsl
      .withFieldComputed[A, Patch, Overrides, Flags](pu, selectorObj, f)
      .value
      .asInstanceOf[Expr[PatcherUsing[A, Patch, ? <: PatcherOverrides, Flags]]]

  def withFieldConst[
      A: Type,
      Patch: Type,
      Overrides <: PatcherOverrides: Type,
      Flags <: PatcherFlags: Type,
      T: Type,
      U: Type
  ](pu: Expr[runtime.WithRuntimeDataStore], selectorObj: Expr[Any], value: Expr[Any])(
      @unused ev: Expr[U <:< T]
  ): Expr[PatcherUsing[A, Patch, ? <: PatcherOverrides, Flags]] =
    PatcherUsingDsl
      .withFieldConst[A, Patch, Overrides, Flags](pu, selectorObj, value)
      .value
      .asInstanceOf[Expr[PatcherUsing[A, Patch, ? <: PatcherOverrides, Flags]]]
}
