package io.scalaland.chimney.internal.compiletime.dsl

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions
import io.scalaland.chimney.dsl.*
import io.scalaland.chimney.partial
import io.scalaland.chimney.internal.compiletime.ChimneyDefinitions
import io.scalaland.chimney.internal.runtime.{IsFunction, Path, TransformerFlags, TransformerOverrides}

import scala.annotation.unused

@CrossMacroBundle
private[chimney] trait PartialTransformerIntoMacros {
  this: MacroCommons & StdExtensions & ChimneyDefinitions & DslMacros =>

  def withTargetFlag[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type
  ](
      ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]],
      selectorTo: Expr[Any]
  ): Expr[TransformerTargetFlagsDsl.OfPartialTransformerInto[From, To, Overrides, Flags, ? <: Path]] =
    partialTransformerIntoWithTargetFlag[From, To, Overrides, Flags](widen(ti), selectorTo).value
      .asInstanceOf[Expr[TransformerTargetFlagsDsl.OfPartialTransformerInto[From, To, Overrides, Flags, ? <: Path]]]

  def withSourceFlag[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type
  ](
      ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]],
      selectorFrom: Expr[Any]
  ): Expr[TransformerSourceFlagsDsl.OfPartialTransformerInto[From, To, Overrides, Flags, ? <: Path]] =
    partialTransformerIntoWithSourceFlag[From, To, Overrides, Flags](widen(ti), selectorFrom).value
      .asInstanceOf[Expr[TransformerSourceFlagsDsl.OfPartialTransformerInto[From, To, Overrides, Flags, ? <: Path]]]

  def withConstructorEitherTo[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      Ctor: Type
  ](ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]], selector: Expr[Any])(f: Expr[Ctor])(
      @unused ev: Expr[IsFunction.Of[Ctor, Either[String, T]]]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withConstructorEitherTo[From, To, Overrides, Flags](widen(ti), selector, widen(f))
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withConstructorEither[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      Ctor: Type
  ](ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]], f: Expr[Ctor])(
      @unused ev: Expr[IsFunction.Of[Ctor, Either[String, To]]]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withConstructorEither[From, To, Overrides, Flags](widen(ti), widen(f))
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withConstructorPartialToFailFast[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      Ctor: Type
  ](ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]], selector: Expr[Any])(f: Expr[Ctor])(
      @unused ev: Expr[IsFunction.Of[Ctor, Boolean => partial.Result[T]]]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withConstructorPartialToFailFast[From, To, Overrides, Flags](widen(ti), selector, widen(f))
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withConstructorPartialFailFast[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      Ctor: Type
  ](ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]], f: Expr[Ctor])(
      @unused ev: Expr[IsFunction.Of[Ctor, Boolean => partial.Result[To]]]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withConstructorPartialFailFast[From, To, Overrides, Flags](widen(ti), widen(f))
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withConstructorPartialTo[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      Ctor: Type
  ](ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]], selector: Expr[Any])(f: Expr[Ctor])(
      @unused ev: Expr[IsFunction.Of[Ctor, partial.Result[T]]]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withConstructorPartialTo[From, To, Overrides, Flags](widen(ti), selector, widen(f))
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withConstructorPartial[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      Ctor: Type
  ](ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]], f: Expr[Ctor])(
      @unused ev: Expr[IsFunction.Of[Ctor, partial.Result[To]]]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withConstructorPartial[From, To, Overrides, Flags](widen(ti), widen(f))
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withConstructorTo[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      Ctor: Type
  ](ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]], selector: Expr[Any])(f: Expr[Ctor])(
      @unused ev: Expr[IsFunction.Of[Ctor, T]]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withConstructorTo[From, To, Overrides, Flags](widen(ti), selector, widen(f))
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withConstructor[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      Ctor: Type
  ](ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]], f: Expr[Ctor])(
      @unused ev: Expr[IsFunction.Of[Ctor, To]]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withConstructor[From, To, Overrides, Flags](widen(ti), widen(f))
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withFallbackFrom[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      FromFallback: Type
  ](ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]], selectorFrom: Expr[Any])(
      fallback: Expr[FromFallback]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withFallbackFrom[From, To, Overrides, Flags](
        widen(ti),
        typeOf_??[FromFallback],
        selectorFrom,
        widen(fallback)
      )
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withFallback[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      FromFallback: Type
  ](
      ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]],
      fallback: Expr[FromFallback]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withFallback[From, To, Overrides, Flags](widen(ti), typeOf_??[FromFallback], widen(fallback))
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withSealedSubtypeUnmatched[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type
  ](
      ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]],
      selectorTo: Expr[Any]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withSealedSubtypeUnmatched[From, To, Overrides, Flags](widen(ti), selectorTo)
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withSealedSubtypeRenamed[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      FromSubtype: Type,
      ToSubtype: Type
  ](
      ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withSealedSubtypeRenamed[From, To, Overrides, Flags](widen(ti), typeOf_??[FromSubtype], typeOf_??[ToSubtype])
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withSealedSubtypeHandledPartialFailFast[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      Subtype: Type
  ](
      ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]],
      f: Expr[(Subtype, Boolean) => partial.Result[To]]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withSealedSubtypeHandledPartialFailFast[From, To, Overrides, Flags](widen(ti), widen(f), typeOf_??[Subtype])
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withSealedSubtypeHandledPartial[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      Subtype: Type
  ](
      ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]],
      f: Expr[Subtype => partial.Result[To]]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withSealedSubtypeHandledPartial[From, To, Overrides, Flags](widen(ti), widen(f), typeOf_??[Subtype])
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withSealedSubtypeHandled[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      Subtype: Type
  ](
      ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]],
      f: Expr[Subtype => To]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withSealedSubtypeHandled[From, To, Overrides, Flags](widen(ti), widen(f), typeOf_??[Subtype])
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldUnused[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type
  ](
      ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]],
      selectorFrom: Expr[Any]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withFieldUnused[From, To, Overrides, Flags](widen(ti), selectorFrom)
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldRenamed[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      U: Type
  ](
      ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]],
      selectorFrom: Expr[Any],
      selectorTo: Expr[Any]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withFieldRenamed[From, To, Overrides, Flags](widen(ti), selectorFrom, selectorTo)
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldComputedPartialFromFailFast[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      S: Type,
      T: Type,
      U: Type
  ](ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]], selectorFrom: Expr[Any])(
      selectorTo: Expr[Any],
      f: Expr[(S, Boolean) => partial.Result[U]]
  )(@unused ev: Expr[U <:< T]): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withFieldComputedPartialFromFailFast[From, To, Overrides, Flags](
        widen(ti),
        selectorFrom,
        selectorTo,
        widen(f)
      )
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldComputedPartialFrom[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      S: Type,
      T: Type,
      U: Type
  ](ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]], selectorFrom: Expr[Any])(
      selectorTo: Expr[Any],
      f: Expr[S => partial.Result[U]]
  )(@unused ev: Expr[U <:< T]): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withFieldComputedPartialFrom[From, To, Overrides, Flags](
        widen(ti),
        selectorFrom,
        selectorTo,
        widen(f)
      )
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldComputedPartialFailFast[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      U: Type
  ](
      ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]],
      selector: Expr[Any],
      f: Expr[(From, Boolean) => partial.Result[U]]
  )(@unused ev: Expr[U <:< T]): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withFieldComputedPartialFailFast[From, To, Overrides, Flags](widen(ti), selector, widen(f))
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldComputedPartial[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      U: Type
  ](
      ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]],
      selector: Expr[Any],
      f: Expr[From => partial.Result[U]]
  )(@unused ev: Expr[U <:< T]): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withFieldComputedPartial[From, To, Overrides, Flags](widen(ti), selector, widen(f))
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldComputedFrom[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      S: Type,
      T: Type,
      U: Type
  ](ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]], selectorFrom: Expr[Any])(
      selectorTo: Expr[Any],
      f: Expr[S => U]
  )(@unused ev: Expr[U <:< T]): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withFieldComputedFrom[From, To, Overrides, Flags](widen(ti), selectorFrom, selectorTo, widen(f))
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldComputed[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      U: Type
  ](ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]], selector: Expr[Any], f: Expr[From => U])(
      @unused ev: Expr[U <:< T]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withFieldComputed[From, To, Overrides, Flags](widen(ti), selector, widen(f))
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldConstPartial[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      U: Type
  ](ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]], selector: Expr[Any], value: Expr[partial.Result[U]])(
      @unused ev: Expr[U <:< T]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withFieldConstPartial[From, To, Overrides, Flags](widen(ti), selector, widen(value))
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  def withFieldConst[
      From: Type,
      To: Type,
      Overrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      U: Type
  ](ti: Expr[PartialTransformerInto[From, To, Overrides, Flags]], selector: Expr[Any], value: Expr[U])(
      @unused ev: Expr[U <:< T]
  ): Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]] =
    PartialTransformerIntoDsl
      .withFieldConst[From, To, Overrides, Flags](widen(ti), selector, widen(value))
      .value
      .asInstanceOf[Expr[PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags]]]

  // Hearth's shared `Expr` is invariant, while the DSL values and arguments are subtypes of the shared bodies'
  // parameter types. `expr.upcast[B]` is not enough: on Scala 2 it ascribes the tree (`(expr: B)`), which changes the
  // generated code and hides the argument's own type from the bodies that read it (e.g. the constructor's type in
  // `withConstructorEither`).
  private def widen[A, B](expr: Expr[A]): Expr[B] = expr.asInstanceOf[Expr[B]]
}
