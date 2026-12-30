package io.scalaland.chimney.internal.compiletime.dsl

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions
import io.scalaland.chimney.dsl.*
import io.scalaland.chimney.internal.compiletime.ChimneyDefinitions
import io.scalaland.chimney.internal.runtime.{TransformerFlags, TransformerOverrides}

@CrossMacroBundle
private[chimney] trait CodecDefinitionMacros { this: MacroCommons & StdExtensions & ChimneyDefinitions & DslMacros =>

  def withSealedSubtypeRenamed[
      Domain: Type,
      Dto: Type,
      EncodeOverrides <: TransformerOverrides: Type,
      DecodeOverrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      DomainSubtype: Type,
      DtoSubtype: Type
  ](
      cd: Expr[Any]
  ): Expr[CodecDefinition[Domain, Dto, ? <: TransformerOverrides, ? <: TransformerOverrides, Flags]] =
    CodecDefinitionDsl
      .withSealedSubtypeRenamed[Domain, Dto, EncodeOverrides, DecodeOverrides, Flags](
        cd,
        typeOf_??[DomainSubtype],
        typeOf_??[DtoSubtype]
      )
      .value
      .asInstanceOf[Expr[CodecDefinition[Domain, Dto, ? <: TransformerOverrides, ? <: TransformerOverrides, Flags]]]

  def withFieldRenamed[
      Domain: Type,
      Dto: Type,
      EncodeOverrides <: TransformerOverrides: Type,
      DecodeOverrides <: TransformerOverrides: Type,
      Flags <: TransformerFlags: Type,
      T: Type,
      U: Type
  ](
      cd: Expr[Any],
      selectorDomain: Expr[Any],
      selectorDto: Expr[Any]
  ): Expr[CodecDefinition[Domain, Dto, ? <: TransformerOverrides, ? <: TransformerOverrides, Flags]] =
    CodecDefinitionDsl
      .withFieldRenamed[Domain, Dto, EncodeOverrides, DecodeOverrides, Flags](
        cd,
        selectorDomain,
        selectorDto
      )
      .value
      .asInstanceOf[Expr[CodecDefinition[Domain, Dto, ? <: TransformerOverrides, ? <: TransformerOverrides, Flags]]]
}
