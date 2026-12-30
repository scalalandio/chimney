package io.scalaland.chimney.internal.compiletime.dsl

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions
import io.scalaland.chimney.dsl.*
import io.scalaland.chimney.internal.compiletime.ChimneyDefinitions
import io.scalaland.chimney.internal.runtime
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
    transformerDefinitionWithTargetFlag[From, To, Overrides, Flags](td, selectorTo).value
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
    transformerDefinitionWithSourceFlag[From, To, Overrides, Flags](td, selectorFrom).value
      .asInstanceOf[Expr[TransformerSourceFlagsDsl.OfTransformerDefinition[From, To, Overrides, Flags, ? <: Path]]]

  def withConstructorTo[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      Ctor: Type
  ](td: Expr[runtime.WithRuntimeDataStore], selector: Expr[Any])(
      f: Expr[Any]
  )(@unused ev: Expr[IsFunction.Of[Ctor, T]]): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withConstructorTo[From, To, Overrides, Flags](td, selector, f)
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withConstructor[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      Ctor: Type
  ](td: Expr[runtime.WithRuntimeDataStore], f: Expr[Any])(
      @unused ev: Expr[IsFunction.Of[Ctor, To]]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withConstructor[From, To, Overrides, Flags](td, f)
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withFallbackFrom[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      FromFallback: Type
  ](td: Expr[runtime.WithRuntimeDataStore], selectorFrom: Expr[Any])(
      fallback: Expr[Any]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withFallbackFrom[From, To, Overrides, Flags](
        td,
        typeOf_??[FromFallback],
        selectorFrom,
        fallback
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
      td: Expr[runtime.WithRuntimeDataStore],
      fallback: Expr[Any]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withFallback[From, To, Overrides, Flags](td, typeOf_??[FromFallback], fallback)
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withSealedSubtypeUnmatched[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type
  ](
      td: Expr[runtime.WithRuntimeDataStore],
      selectorTo: Expr[Any]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withSealedSubtypeUnmatched[From, To, Overrides, Flags](td, selectorTo)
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
      td: Expr[runtime.WithRuntimeDataStore]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withSealedSubtypeRenamed[From, To, Overrides, Flags](td, typeOf_??[FromSubtype], typeOf_??[ToSubtype])
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withSealedSubtypeHandled[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      Subtype: Type
  ](
      td: Expr[runtime.WithRuntimeDataStore],
      f: Expr[Any]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withSealedSubtypeHandled[From, To, Overrides, Flags](td, f, typeOf_??[Subtype])
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldUnused[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type
  ](
      td: Expr[runtime.WithRuntimeDataStore],
      selectorFrom: Expr[Any]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withFieldUnused[From, To, Overrides, Flags](td, selectorFrom)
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
      td: Expr[runtime.WithRuntimeDataStore],
      selectorFrom: Expr[Any],
      selectorTo: Expr[Any]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withFieldRenamed[From, To, Overrides, Flags](td, selectorFrom, selectorTo)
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
  ](td: Expr[runtime.WithRuntimeDataStore], selectorFrom: Expr[Any])(
      selectorTo: Expr[Any],
      f: Expr[Any]
  )(@unused ev: Expr[U <:< T]): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withFieldComputedFrom[From, To, Overrides, Flags](td, selectorFrom, selectorTo, f)
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldComputed[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      U: Type
  ](td: Expr[runtime.WithRuntimeDataStore], selector: Expr[Any], f: Expr[Any])(
      @unused ev: Expr[U <:< T]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withFieldComputed[From, To, Overrides, Flags](td, selector, f)
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldConst[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      U: Type
  ](td: Expr[runtime.WithRuntimeDataStore], selector: Expr[Any], value: Expr[Any])(
      @unused ev: Expr[U <:< T]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionDsl
      .withFieldConst[From, To, Overrides, Flags](td, selector, value)
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]
}
