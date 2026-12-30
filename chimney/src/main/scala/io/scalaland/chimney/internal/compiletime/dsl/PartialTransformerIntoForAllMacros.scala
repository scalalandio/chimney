package io.scalaland.chimney.internal.compiletime.dsl

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions
import io.scalaland.chimney.dsl.*
import io.scalaland.chimney.partial
import io.scalaland.chimney.internal.compiletime.ChimneyDefinitions
import io.scalaland.chimney.internal.runtime.{TransformerFlags, TransformerOverrides}

import scala.annotation.unused

@CrossMacroBundle
private[chimney] trait PartialTransformerIntoForAllMacros {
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
      ti: Expr[PartialTransformerIntoForAll[From, To, Overrides, Flags, FromMatch, ToMatch]],
      selector: Expr[Any],
      f: Expr[FromMatch => partial.Result[U]]
  )(@unused ev: Expr[U <:< T]): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoForAllDsl
      .withFieldComputedPartial[From, To, Overrides, Flags, FromMatch, ToMatch](widen(ti), selector, widen(f))
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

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
      ti: Expr[PartialTransformerIntoForAll[From, To, Overrides, Flags, FromMatch, ToMatch]],
      selector: Expr[Any],
      f: Expr[FromMatch => U]
  )(@unused ev: Expr[U <:< T]): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoForAllDsl
      .withFieldComputed[From, To, Overrides, Flags, FromMatch, ToMatch](widen(ti), selector, widen(f))
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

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
      ti: Expr[PartialTransformerIntoForAll[From, To, Overrides, Flags, FromMatch, ToMatch]],
      selector: Expr[Any],
      value: Expr[U]
  )(@unused ev: Expr[U <:< T]): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoForAllDsl
      .withFieldConst[From, To, Overrides, Flags, FromMatch, ToMatch](widen(ti), selector, widen(value))
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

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
      ti: Expr[PartialTransformerIntoForAll[From, To, Overrides, Flags, FromMatch, ToMatch]],
      selectorFrom: Expr[Any],
      selectorTo: Expr[Any]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoForAllDsl
      .withFieldRenamed[From, To, Overrides, Flags, FromMatch, ToMatch](
        widen(ti),
        selectorFrom,
        selectorTo
      )
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  // Hearth's shared `Expr` is invariant, while the DSL values and arguments are subtypes of the shared bodies'
  // parameter types. `expr.upcast[B]` is not enough: on Scala 2 it ascribes the tree (`(expr: B)`), which changes the
  // generated code and hides the argument's own type from the bodies that read it (e.g. the constructor's type in
  // `withConstructorEither`).
  private def widen[A, B](expr: Expr[A]): Expr[B] = expr.asInstanceOf[Expr[B]]
}
