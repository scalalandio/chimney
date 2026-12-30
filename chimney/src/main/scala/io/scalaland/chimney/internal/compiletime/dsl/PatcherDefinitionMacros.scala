package io.scalaland.chimney.internal.compiletime.dsl

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions
import io.scalaland.chimney.dsl.*
import io.scalaland.chimney.internal.compiletime.ChimneyDefinitions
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
    patcherDefinitionWithPatchedValueFlag[A, Patch, Overrides, Flags](widen(pd), selectorObj).value
      .asInstanceOf[Expr[PatcherPatchedValueFlagsDsl.OfPatcherDefinition[A, Patch, Overrides, Flags, ? <: Path]]]

  def withFieldIgnored[A: Type, Patch: Type, Overrides <: PatcherOverrides: Type, Flags <: PatcherFlags: Type, T: Type](
      pd: Expr[PatcherDefinition[A, Patch, Overrides, Flags]],
      selectorPatch: Expr[Any]
  ): Expr[PatcherDefinition[A, Patch, ? <: PatcherOverrides, Flags]] =
    PatcherDefinitionDsl
      .withFieldIgnored[A, Patch, Overrides, Flags](widen(pd), selectorPatch)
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
  ](pd: Expr[PatcherDefinition[A, Patch, Overrides, Flags]], selectorPatch: Expr[Any])(
      selectorObj: Expr[Any],
      f: Expr[S => U]
  )(@unused ev: Expr[U <:< T]): Expr[PatcherDefinition[A, Patch, ? <: PatcherOverrides, Flags]] =
    PatcherDefinitionDsl
      .withFieldComputedFrom[A, Patch, Overrides, Flags](widen(pd), selectorPatch, selectorObj, widen(f))
      .value
      .asInstanceOf[Expr[PatcherDefinition[A, Patch, ? <: PatcherOverrides, Flags]]]

  def withFieldComputed[
      A: Type,
      Patch: Type,
      Overrides <: PatcherOverrides: Type,
      Flags <: PatcherFlags: Type,
      T: Type,
      U: Type
  ](pd: Expr[PatcherDefinition[A, Patch, Overrides, Flags]], selectorObj: Expr[Any], f: Expr[Patch => U])(
      @unused ev: Expr[U <:< T]
  ): Expr[PatcherDefinition[A, Patch, ? <: PatcherOverrides, Flags]] =
    PatcherDefinitionDsl
      .withFieldComputed[A, Patch, Overrides, Flags](widen(pd), selectorObj, widen(f))
      .value
      .asInstanceOf[Expr[PatcherDefinition[A, Patch, ? <: PatcherOverrides, Flags]]]

  def withFieldConst[
      A: Type,
      Patch: Type,
      Overrides <: PatcherOverrides: Type,
      Flags <: PatcherFlags: Type,
      T: Type,
      U: Type
  ](pd: Expr[PatcherDefinition[A, Patch, Overrides, Flags]], selectorObj: Expr[Any], value: Expr[U])(
      @unused ev: Expr[U <:< T]
  ): Expr[PatcherDefinition[A, Patch, ? <: PatcherOverrides, Flags]] =
    PatcherDefinitionDsl
      .withFieldConst[A, Patch, Overrides, Flags](widen(pd), selectorObj, widen(value))
      .value
      .asInstanceOf[Expr[PatcherDefinition[A, Patch, ? <: PatcherOverrides, Flags]]]

  // Hearth's shared `Expr` is invariant, while the DSL values and arguments are subtypes of the shared bodies'
  // parameter types. `expr.upcast[B]` is not enough: on Scala 2 it ascribes the tree (`(expr: B)`), which changes the
  // generated code and hides the argument's own type from the bodies that read it (e.g. the constructor's type in
  // `withConstructorEither`).
  private def widen[A, B](expr: Expr[A]): Expr[B] = expr.asInstanceOf[Expr[B]]
}
