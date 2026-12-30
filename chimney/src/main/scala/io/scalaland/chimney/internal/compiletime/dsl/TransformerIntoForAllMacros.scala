package io.scalaland.chimney.internal.compiletime.dsl

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions
import io.scalaland.chimney.dsl.*
import io.scalaland.chimney.internal.compiletime.ChimneyDefinitions
import io.scalaland.chimney.internal.runtime.{TransformerFlags, TransformerOverrides}

import scala.annotation.unused

@CrossMacroBundle
private[chimney] trait TransformerIntoForAllMacros {
  this: MacroCommons & StdExtensions & ChimneyDefinitions & DslMacros =>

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
      ti: Expr[TransformerIntoForAll[From, To, Overrides, Flags, FromMatch, ToMatch]],
      selector: Expr[Any],
      f: Expr[Any]
  )(@unused ev: Expr[U <:< T]): Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerIntoForAllDsl
      .withFieldComputed[From, To, Overrides, Flags, FromMatch, ToMatch](ti, selector, f)
      .value
      .asInstanceOf[Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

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
      ti: Expr[TransformerIntoForAll[From, To, Overrides, Flags, FromMatch, ToMatch]],
      selector: Expr[Any],
      value: Expr[Any]
  )(@unused ev: Expr[U <:< T]): Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerIntoForAllDsl
      .withFieldConst[From, To, Overrides, Flags, FromMatch, ToMatch](ti, selector, value)
      .value
      .asInstanceOf[Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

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
      ti: Expr[TransformerIntoForAll[From, To, Overrides, Flags, FromMatch, ToMatch]],
      selectorFrom: Expr[Any],
      selectorTo: Expr[Any]
  ): Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerIntoForAllDsl
      .withFieldRenamed[From, To, Overrides, Flags, FromMatch, ToMatch](
        ti,
        selectorFrom,
        selectorTo
      )
      .value
      .asInstanceOf[Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]]]
}
