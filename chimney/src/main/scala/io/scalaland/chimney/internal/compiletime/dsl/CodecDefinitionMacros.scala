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
      cd: Expr[CodecDefinition[Domain, Dto, EncodeOverrides, DecodeOverrides, Flags]]
  ): Expr[CodecDefinition[Domain, Dto, ? <: TransformerOverrides, ? <: TransformerOverrides, Flags]] =
    CodecDefinitionDsl
      .withSealedSubtypeRenamed[Domain, Dto, EncodeOverrides, DecodeOverrides, Flags](
        widen(cd),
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
      cd: Expr[CodecDefinition[Domain, Dto, EncodeOverrides, DecodeOverrides, Flags]],
      selectorDomain: Expr[Any],
      selectorDto: Expr[Any]
  ): Expr[CodecDefinition[Domain, Dto, ? <: TransformerOverrides, ? <: TransformerOverrides, Flags]] =
    CodecDefinitionDsl
      .withFieldRenamed[Domain, Dto, EncodeOverrides, DecodeOverrides, Flags](
        widen(cd),
        selectorDomain,
        selectorDto
      )
      .value
      .asInstanceOf[Expr[CodecDefinition[Domain, Dto, ? <: TransformerOverrides, ? <: TransformerOverrides, Flags]]]

  // Hearth's shared `Expr` is invariant, while the DSL values and arguments are subtypes of the shared bodies'
  // parameter types. `expr.upcast[B]` is not enough: on Scala 2 it ascribes the tree (`(expr: B)`), which changes the
  // generated code and hides the argument's own type from the bodies that read it (e.g. the constructor's type in
  // `withConstructorEither`).
  private def widen[A, B](expr: Expr[A]): Expr[B] = expr.asInstanceOf[Expr[B]]
}
