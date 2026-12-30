package io.scalaland.chimney.internal.compiletime.derivation.transformer

import io.scalaland.chimney.dsl.{
  CodecDefinition,
  IsoDefinition,
  PartialTransformerDefinition,
  PartialTransformerInto,
  TransformerDefinition,
  TransformerInto
}
import io.scalaland.chimney.{Codec, Iso, PartialTransformer, Transformer}
import io.scalaland.chimney.internal.compiletime.derivation.DerivationPlatform
import io.scalaland.chimney.internal.runtime
import io.scalaland.chimney.partial

import scala.annotation.unused
import scala.quoted.{Expr, Type}

/** The Scala 3 implementation of the derivations of [[TransformerMacros]] configured by the DSL. */
private[compiletime] trait TransformerDerivationPlatform {
  this: hearth.MacroCommonsScala3 & Derivation & Gateway & DerivationPlatform =>

  import quotes.*, quotes.reflect.*

  def deriveTotalTransformationWithConfig[
      From: Type,
      To: Type,
      Overrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      ti: Expr[TransformerInto[From, To, Overrides, Flags]],
      @unused tc: Expr[io.scalaland.chimney.dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[To] = {
    val td = '{ $ti.td }
    (resolveOverridesAndFlagsTypes(td): @unchecked) match {
      case ('[type o <: runtime.TransformerOverrides; o], '[type f <: runtime.TransformerFlags; f]) =>
        deriveTotalTransformationResult[From, To, o, f, ImplicitScopeFlags](
          '{ $ti.source },
          flattenedRuntimeDataStore(td.asInstanceOf[Expr[TransformerDefinition[From, To, o, f]]])(td =>
            '{ $td.runtimeData }
          )
        )
    }
  }

  def deriveTotalTransformerWithConfig[
      From: Type,
      To: Type,
      Overrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      td: Expr[TransformerDefinition[From, To, Overrides, Flags]],
      @unused tc: Expr[io.scalaland.chimney.dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[Transformer[From, To]] =
    (resolveOverridesAndFlagsTypes(td): @unchecked) match {
      case ('[type o <: runtime.TransformerOverrides; o], '[type f <: runtime.TransformerFlags; f]) =>
        deriveTotalTransformer[From, To, o, f, ImplicitScopeFlags](runtimeDataStore =
          flattenedRuntimeDataStore(td.asInstanceOf[Expr[TransformerDefinition[From, To, o, f]]])(td =>
            '{ $td.runtimeData }
          )
        )
    }

  def derivePartialTransformationWithConfig[
      From: Type,
      To: Type,
      Overrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      pti: Expr[PartialTransformerInto[From, To, Overrides, Flags]],
      @unused tc: Expr[io.scalaland.chimney.dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[partial.Result[To]] =
    derivePartialTransformation[From, To, Overrides, Flags, ImplicitScopeFlags](pti, failFast = false)

  def derivePartialTransformationWithConfigFailFast[
      From: Type,
      To: Type,
      Overrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      pti: Expr[PartialTransformerInto[From, To, Overrides, Flags]],
      @unused tc: Expr[io.scalaland.chimney.dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[partial.Result[To]] =
    derivePartialTransformation[From, To, Overrides, Flags, ImplicitScopeFlags](pti, failFast = true)

  private def derivePartialTransformation[
      From: Type,
      To: Type,
      Overrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      pti: Expr[PartialTransformerInto[From, To, Overrides, Flags]],
      failFast: Boolean
  ): Expr[partial.Result[To]] = {
    val td = '{ $pti.td }
    (resolveOverridesAndFlagsTypes(td): @unchecked) match {
      case ('[type o <: runtime.TransformerOverrides; o], '[type f <: runtime.TransformerFlags; f]) =>
        derivePartialTransformationResult[From, To, o, f, ImplicitScopeFlags](
          '{ $pti.source },
          Expr(failFast),
          flattenedRuntimeDataStore(td.asInstanceOf[Expr[PartialTransformerDefinition[From, To, o, f]]])(td =>
            '{ $td.runtimeData }
          )
        )
    }
  }

  def derivePartialTransformerWithConfig[
      From: Type,
      To: Type,
      Overrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      td: Expr[PartialTransformerDefinition[From, To, Overrides, Flags]],
      @unused tc: Expr[io.scalaland.chimney.dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[PartialTransformer[From, To]] =
    (resolveOverridesAndFlagsTypes(td): @unchecked) match {
      case ('[type o <: runtime.TransformerOverrides; o], '[type f <: runtime.TransformerFlags; f]) =>
        derivePartialTransformer[From, To, o, f, ImplicitScopeFlags](runtimeDataStore =
          flattenedRuntimeDataStore(td.asInstanceOf[Expr[PartialTransformerDefinition[From, To, o, f]]])(td =>
            '{ $td.runtimeData }
          )
        )
    }

  def deriveIsoWithConfig[
      First: Type,
      Second: Type,
      FirstOverrides <: runtime.TransformerOverrides: Type,
      SecondOverrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      id: Expr[IsoDefinition[First, Second, FirstOverrides, SecondOverrides, Flags]],
      @unused tc: Expr[io.scalaland.chimney.dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[Iso[First, Second]] =
    '{
      Iso[First, Second](
        first = ${
          deriveTotalTransformer[First, Second, FirstOverrides, Flags, ImplicitScopeFlags](runtimeDataStore = '{
            $id.first.runtimeData
          })
        },
        second = ${
          deriveTotalTransformer[Second, First, SecondOverrides, Flags, ImplicitScopeFlags](runtimeDataStore = '{
            $id.second.runtimeData
          })
        }
      )
    }

  def deriveCodecWithConfig[
      Domain: Type,
      Dto: Type,
      EncodeOverrides <: runtime.TransformerOverrides: Type,
      DecodeOverrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      cd: Expr[CodecDefinition[Domain, Dto, EncodeOverrides, DecodeOverrides, Flags]],
      @unused tc: Expr[io.scalaland.chimney.dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[Codec[Domain, Dto]] =
    '{
      Codec[Domain, Dto](
        encode = ${
          deriveTotalTransformer[Domain, Dto, EncodeOverrides, Flags, ImplicitScopeFlags](runtimeDataStore = '{
            $cd.encode.runtimeData
          })
        },
        decode = ${
          derivePartialTransformer[Dto, Domain, DecodeOverrides, Flags, ImplicitScopeFlags](runtimeDataStore = '{
            $cd.decode.runtimeData
          })
        }
      )
    }

  // A DSL value's type arguments seen through an inline method's `this` can be the declared bounds rather than the
  // refined types that the DSL macros returned, so they are read from the value itself.
  private def resolveOverridesAndFlagsTypes(td: Expr[?]): (Type[?], Type[?]) =
    resolveOverridesAndFlags(td.asTerm)
      .map { case (overrides, flags) => (overrides.Underlying, flags.Underlying) }
      .getOrElse(
        report.errorAndAbort(s"Could not resolve Overrides and Flags type arguments from: ${td.asTerm.tpe.show}")
      )
}
