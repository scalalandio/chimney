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
      id: Expr[Any]
  ): Expr[IsoDefinition[First, Second, ? <: TransformerOverrides, ? <: TransformerOverrides, Flags]] =
    IsoDefinitionDsl
      .withSealedSubtypeRenamed[First, Second, FirstOverrides, SecondOverrides, Flags](
        id,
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
      id: Expr[Any],
      selectorFirst: Expr[Any],
      selectorSecond: Expr[Any]
  ): Expr[IsoDefinition[First, Second, ? <: TransformerOverrides, ? <: TransformerOverrides, Flags]] =
    IsoDefinitionDsl
      .withFieldRenamed[First, Second, FirstOverrides, SecondOverrides, Flags](
        id,
        selectorFirst,
        selectorSecond
      )
      .value
      .asInstanceOf[Expr[IsoDefinition[First, Second, ? <: TransformerOverrides, ? <: TransformerOverrides, Flags]]]
}
