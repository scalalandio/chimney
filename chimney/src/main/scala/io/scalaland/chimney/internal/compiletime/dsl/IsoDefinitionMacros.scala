package io.scalaland.chimney.internal.compiletime.dsl

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions
import io.scalaland.chimney.dsl.*
import io.scalaland.chimney.internal.compiletime.ChimneyDefinitions
import io.scalaland.chimney.internal.runtime.{TransformerFlags, TransformerOverrides}

@CrossMacroBundle
private[chimney] trait IsoDefinitionMacros { this: MacroCommons & StdExtensions & ChimneyDefinitions & DslMacros =>

  def withSealedSubtypeRenamed[
      First: Type,
      Second: Type,
      FirstOverrides <: TransformerOverrides: Type,
      SecondOverrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      FirstSubtype: Type,
      SecondSubtype: Type
  ](
      id: Expr[IsoDefinition[First, Second, FirstOverrides, SecondOverrides, Flags]]
  ): Expr[IsoDefinition[First, Second, ? <: TransformerOverrides, ? <: TransformerOverrides, Flags]] =
    IsoDefinitionDsl
      .withSealedSubtypeRenamed[First, Second, FirstOverrides, SecondOverrides, Flags](
        widen(id),
        typeOf_??[FirstSubtype],
        typeOf_??[SecondSubtype]
      )
      .value
      .asInstanceOf[Expr[IsoDefinition[First, Second, ? <: TransformerOverrides, ? <: TransformerOverrides, Flags]]]

  def withFieldRenamed[
      First: Type,
      Second: Type,
      FirstOverrides <: TransformerOverrides: Type,
      SecondOverrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      U: Type
  ](
      id: Expr[IsoDefinition[First, Second, FirstOverrides, SecondOverrides, Flags]],
      selectorFirst: Expr[Any],
      selectorSecond: Expr[Any]
  ): Expr[IsoDefinition[First, Second, ? <: TransformerOverrides, ? <: TransformerOverrides, Flags]] =
    IsoDefinitionDsl
      .withFieldRenamed[First, Second, FirstOverrides, SecondOverrides, Flags](
        widen(id),
        selectorFirst,
        selectorSecond
      )
      .value
      .asInstanceOf[Expr[IsoDefinition[First, Second, ? <: TransformerOverrides, ? <: TransformerOverrides, Flags]]]

  // Hearth's shared `Expr` is invariant, while the DSL values and arguments are subtypes of the shared bodies'
  // parameter types. `expr.upcast[B]` is not enough: on Scala 2 it ascribes the tree (`(expr: B)`), which changes the
  // generated code and hides the argument's own type from the bodies that read it (e.g. the constructor's type in
  // `withConstructorEither`).
  private def widen[A, B](expr: Expr[A]): Expr[B] = expr.asInstanceOf[Expr[B]]
}
