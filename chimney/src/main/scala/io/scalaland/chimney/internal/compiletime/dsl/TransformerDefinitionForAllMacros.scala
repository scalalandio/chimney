package io.scalaland.chimney.internal.compiletime.dsl

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions
import io.scalaland.chimney.dsl.*
import io.scalaland.chimney.internal.compiletime.ChimneyDefinitions
import io.scalaland.chimney.internal.runtime.{TransformerFlags, TransformerOverrides}

import scala.annotation.unused

@CrossMacroBundle
private[chimney] trait TransformerDefinitionForAllMacros {
  this: MacroCommons & StdExtensions & ChimneyDefinitions & DslMacros =>

  def withFieldComputedPartial[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      FromMatch: Type,
      ToMatch: Type,
      T: Type,
      U: Type
  ](
      td: Expr[TransformerDefinitionForAll[From, To, Overrides, Flags, FromMatch, ToMatch]],
      selector: Expr[Any],
      f: Expr[Any]
  )(@unused ev: Expr[U <:< T]): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionForAllDsl
      .withFieldComputedPartial[From, To, Overrides, Flags, FromMatch, ToMatch](td, selector, f)
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldComputed[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      FromMatch: Type,
      ToMatch: Type,
      T: Type,
      U: Type
  ](
      td: Expr[TransformerDefinitionForAll[From, To, Overrides, Flags, FromMatch, ToMatch]],
      selector: Expr[Any],
      f: Expr[Any]
  )(@unused ev: Expr[U <:< T]): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionForAllDsl
      .withFieldComputed[From, To, Overrides, Flags, FromMatch, ToMatch](td, selector, f)
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldConst[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      FromMatch: Type,
      ToMatch: Type,
      T: Type,
      U: Type
  ](
      td: Expr[TransformerDefinitionForAll[From, To, Overrides, Flags, FromMatch, ToMatch]],
      selector: Expr[Any],
      value: Expr[Any]
  )(@unused ev: Expr[U <:< T]): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionForAllDsl
      .withFieldConst[From, To, Overrides, Flags, FromMatch, ToMatch](td, selector, value)
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldRenamed[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      FromMatch: Type,
      ToMatch: Type,
      T: Type,
      U: Type
  ](
      td: Expr[TransformerDefinitionForAll[From, To, Overrides, Flags, FromMatch, ToMatch]],
      selectorFrom: Expr[Any],
      selectorTo: Expr[Any]
  ): Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerDefinitionForAllDsl
      .withFieldRenamed[From, To, Overrides, Flags, FromMatch, ToMatch](
        td,
        selectorFrom,
        selectorTo
      )
      .value
      .asInstanceOf[Expr[TransformerDefinition[From, To, ? <: TransformerOverrides, Flags]]]
}
