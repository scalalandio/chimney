package io.scalaland.chimney.internal.compiletime.dsl

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions
import io.scalaland.chimney.dsl.*
import io.scalaland.chimney.internal.compiletime.ChimneyDefinitions
import io.scalaland.chimney.internal.runtime.{IsFunction, Path, TransformerFlags, TransformerOverrides}

import scala.annotation.unused

@CrossMacroBundle
private[chimney] trait TransformerIntoMacros { this: MacroCommons & StdExtensions & ChimneyDefinitions & DslMacros =>

  def withTargetFlag[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type
  ](
      ti: Expr[TransformerInto[From, To, Overrides, Flags]],
      selectorTo: Expr[Any]
  ): Expr[TransformerTargetFlagsDsl.OfTransformerInto[From, To, Overrides, Flags, ? <: Path]] =
    transformerIntoWithTargetFlag[From, To, Overrides, Flags](widen(ti), selectorTo).value
      .asInstanceOf[Expr[TransformerTargetFlagsDsl.OfTransformerInto[From, To, Overrides, Flags, ? <: Path]]]

  def withSourceFlag[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type
  ](
      ti: Expr[TransformerInto[From, To, Overrides, Flags]],
      selectorFrom: Expr[Any]
  ): Expr[TransformerSourceFlagsDsl.OfTransformerInto[From, To, Overrides, Flags, ? <: Path]] =
    transformerIntoWithSourceFlag[From, To, Overrides, Flags](widen(ti), selectorFrom).value
      .asInstanceOf[Expr[TransformerSourceFlagsDsl.OfTransformerInto[From, To, Overrides, Flags, ? <: Path]]]

  def withConstructorTo[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      Ctor: Type
  ](ti: Expr[TransformerInto[From, To, Overrides, Flags]], selector: Expr[Any])(
      f: Expr[Ctor]
  )(@unused ev: Expr[IsFunction.Of[Ctor, T]]): Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerIntoDsl
      .withConstructorTo[From, To, Overrides, Flags](widen(ti), selector, widen(f))
      .value
      .asInstanceOf[Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withConstructor[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      Ctor: Type
  ](ti: Expr[TransformerInto[From, To, Overrides, Flags]], f: Expr[Ctor])(
      @unused ev: Expr[IsFunction.Of[Ctor, To]]
  ): Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerIntoDsl
      .withConstructor[From, To, Overrides, Flags](widen(ti), widen(f))
      .value
      .asInstanceOf[Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withFallbackFrom[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      FromFallback: Type
  ](ti: Expr[TransformerInto[From, To, Overrides, Flags]], selectorFrom: Expr[Any])(
      fallback: Expr[FromFallback]
  ): Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerIntoDsl
      .withFallbackFrom[From, To, Overrides, Flags](
        widen(ti),
        typeOf_??[FromFallback],
        selectorFrom,
        widen(fallback)
      )
      .value
      .asInstanceOf[Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withFallback[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      FromFallback: Type
  ](
      ti: Expr[TransformerInto[From, To, Overrides, Flags]],
      fallback: Expr[FromFallback]
  ): Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerIntoDsl
      .withFallback[From, To, Overrides, Flags](widen(ti), typeOf_??[FromFallback], widen(fallback))
      .value
      .asInstanceOf[Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withSealedSubtypeUnmatched[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type
  ](
      ti: Expr[TransformerInto[From, To, Overrides, Flags]],
      selectorTo: Expr[Any]
  ): Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerIntoDsl
      .withSealedSubtypeUnmatched[From, To, Overrides, Flags](widen(ti), selectorTo)
      .value
      .asInstanceOf[Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withSealedSubtypeRenamed[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      FromSubtype: Type,
      ToSubtype: Type
  ](
      ti: Expr[TransformerInto[From, To, Overrides, Flags]]
  ): Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerIntoDsl
      .withSealedSubtypeRenamed[From, To, Overrides, Flags](widen(ti), typeOf_??[FromSubtype], typeOf_??[ToSubtype])
      .value
      .asInstanceOf[Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withSealedSubtypeHandled[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      Subtype: Type
  ](
      ti: Expr[TransformerInto[From, To, Overrides, Flags]],
      f: Expr[Subtype => To]
  ): Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerIntoDsl
      .withSealedSubtypeHandled[From, To, Overrides, Flags](widen(ti), widen(f), typeOf_??[Subtype])
      .value
      .asInstanceOf[Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldUnused[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type
  ](
      ti: Expr[TransformerInto[From, To, Overrides, Flags]],
      selectorFrom: Expr[Any]
  ): Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerIntoDsl
      .withFieldUnused[From, To, Overrides, Flags](widen(ti), selectorFrom)
      .value
      .asInstanceOf[Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldRenamed[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      U: Type
  ](
      ti: Expr[TransformerInto[From, To, Overrides, Flags]],
      selectorFrom: Expr[Any],
      selectorTo: Expr[Any]
  ): Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerIntoDsl
      .withFieldRenamed[From, To, Overrides, Flags](widen(ti), selectorFrom, selectorTo)
      .value
      .asInstanceOf[Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldComputedFrom[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      S: Type,
      T: Type,
      U: Type
  ](ti: Expr[TransformerInto[From, To, Overrides, Flags]], selectorFrom: Expr[Any])(
      selectorTo: Expr[Any],
      f: Expr[S => U]
  )(@unused ev: Expr[U <:< T]): Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerIntoDsl
      .withFieldComputedFrom[From, To, Overrides, Flags](widen(ti), selectorFrom, selectorTo, widen(f))
      .value
      .asInstanceOf[Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldComputed[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      U: Type
  ](ti: Expr[TransformerInto[From, To, Overrides, Flags]], selector: Expr[Any], f: Expr[From => U])(
      @unused ev: Expr[U <:< T]
  ): Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerIntoDsl
      .withFieldComputed[From, To, Overrides, Flags](widen(ti), selector, widen(f))
      .value
      .asInstanceOf[Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldConst[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      U: Type
  ](ti: Expr[TransformerInto[From, To, Overrides, Flags]], selector: Expr[Any], value: Expr[U])(
      @unused ev: Expr[U <:< T]
  ): Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    TransformerIntoDsl
      .withFieldConst[From, To, Overrides, Flags](widen(ti), selector, widen(value))
      .value
      .asInstanceOf[Expr[TransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  // Hearth's shared `Expr` is invariant, while the DSL values and arguments are subtypes of the shared bodies'
  // parameter types. `expr.upcast[B]` is not enough: on Scala 2 it ascribes the tree (`(expr: B)`), which changes the
  // generated code and hides the argument's own type from the bodies that read it (e.g. the constructor's type in
  // `withConstructorEither`).
  private def widen[A, B](expr: Expr[A]): Expr[B] = expr.asInstanceOf[Expr[B]]
}
