package io.scalaland.chimney.internal.compiletime.dsl

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions
import io.scalaland.chimney.dsl.*
import io.scalaland.chimney.internal.compiletime.ChimneyDefinitions
import io.scalaland.chimney.internal.runtime.{IsFunction, Path, TransformerFlags, TransformerOverrides}

import scala.annotation.unused

@CrossMacroBundle
private[chimney] trait TransformerDefinitionMacros {
  this: MacroCommons & StdExtensions & ChimneyDefinitions & DslMacros =>

  def withTargetFlag[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type
  ](
      td: Expr[TransformerDefinition[From, To, Overrides, Flags]],
      selectorTo: Expr[Any]
  ): Expr[TransformerTargetFlagsDsl.OfTransformerDefinition[From, To, Overrides, Flags, ? <: Path]] =
    transformerDefinitionWithTargetFlag[From, To, Overrides, Flags](widen(td), selectorTo).value
      .asInstanceOf[Expr[TransformerTargetFlagsDsl.OfTransformerDefinition[From, To, Overrides, Flags, ? <: Path]]]

  def withSourceFlag[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type
  ](
      td: Expr[TransformerDefinition[From, To, Overrides, Flags]],
      selectorFrom: Expr[Any]
  ): Expr[TransformerSourceFlagsDsl.OfTransformerDefinition[From, To, Overrides, Flags, ? <: Path]] =
    transformerDefinitionWithSourceFlag[From, To, Overrides, Flags](widen(td), selectorFrom).value
      .asInstanceOf[Expr[TransformerSourceFlagsDsl.OfTransformerDefinition[From, To, Overrides, Flags, ? <: Path]]]

  def withConstructorTo[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      Ctor: Type
  ](td: Expr[TransformerDefinition[From, To, Overrides, Flags]], selector: Expr[Any])(
      f: Expr[Ctor]
  )(@unused ev: Expr[IsFunction.Of[Ctor, T]]): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withConstructorTo[From, To, Overrides, Flags](widen(td), selector, widen(f))
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withConstructor[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      Ctor: Type
  ](td: Expr[TransformerDefinition[From, To, Overrides, Flags]], f: Expr[Ctor])(
      @unused ev: Expr[IsFunction.Of[Ctor, To]]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withConstructor[From, To, Overrides, Flags](widen(td), widen(f))
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withFallbackFrom[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      FromFallback: Type
  ](td: Expr[TransformerDefinition[From, To, Overrides, Flags]], selectorFrom: Expr[Any])(
      fallback: Expr[FromFallback]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withFallbackFrom[From, To, Overrides, Flags](
        widen(td),
        typeOf_??[FromFallback],
        selectorFrom,
        widen(fallback)
      )
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withFallback[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      FromFallback: Type
  ](
      td: Expr[TransformerDefinition[From, To, Overrides, Flags]],
      fallback: Expr[FromFallback]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withFallback[From, To, Overrides, Flags](widen(td), typeOf_??[FromFallback], widen(fallback))
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withSealedSubtypeUnmatched[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type
  ](
      td: Expr[TransformerDefinition[From, To, Overrides, Flags]],
      selectorTo: Expr[Any]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withSealedSubtypeUnmatched[From, To, Overrides, Flags](widen(td), selectorTo)
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withSealedSubtypeRenamed[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      FromSubtype: Type,
      ToSubtype: Type
  ](
      td: Expr[TransformerDefinition[From, To, Overrides, Flags]]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withSealedSubtypeRenamed[From, To, Overrides, Flags](widen(td), typeOf_??[FromSubtype], typeOf_??[ToSubtype])
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withSealedSubtypeHandled[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      Subtype: Type
  ](
      td: Expr[TransformerDefinition[From, To, Overrides, Flags]],
      f: Expr[Subtype => To]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withSealedSubtypeHandled[From, To, Overrides, Flags](widen(td), widen(f), typeOf_??[Subtype])
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldUnused[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type
  ](
      td: Expr[TransformerDefinition[From, To, Overrides, Flags]],
      selectorFrom: Expr[Any]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withFieldUnused[From, To, Overrides, Flags](widen(td), selectorFrom)
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldRenamed[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      U: Type
  ](
      td: Expr[TransformerDefinition[From, To, Overrides, Flags]],
      selectorFrom: Expr[Any],
      selectorTo: Expr[Any]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withFieldRenamed[From, To, Overrides, Flags](widen(td), selectorFrom, selectorTo)
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldComputedFrom[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      S: Type,
      T: Type,
      U: Type
  ](td: Expr[TransformerDefinition[From, To, Overrides, Flags]], selectorFrom: Expr[Any])(
      selectorTo: Expr[Any],
      f: Expr[S => U]
  )(@unused ev: Expr[U <:< T]): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withFieldComputedFrom[From, To, Overrides, Flags](widen(td), selectorFrom, selectorTo, widen(f))
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldComputed[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      U: Type
  ](td: Expr[TransformerDefinition[From, To, Overrides, Flags]], selector: Expr[Any], f: Expr[From => U])(
      @unused ev: Expr[U <:< T]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withFieldComputed[From, To, Overrides, Flags](widen(td), selector, widen(f))
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldConst[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      U: Type
  ](td: Expr[TransformerDefinition[From, To, Overrides, Flags]], selector: Expr[Any], value: Expr[U])(
      @unused ev: Expr[U <:< T]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withFieldConst[From, To, Overrides, Flags](widen(td), selector, widen(value))
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  // Hearth's shared `Expr` is invariant, while the DSL values and arguments are subtypes of the shared bodies'
  // parameter types. `expr.upcast[B]` is not enough: on Scala 2 it ascribes the tree (`(expr: B)`), which changes the
  // generated code and hides the argument's own type from the bodies that read it (e.g. the constructor's type in
  // `withConstructorEither`).
  private def widen[A, B](expr: Expr[A]): Expr[B] = expr.asInstanceOf[Expr[B]]
}
