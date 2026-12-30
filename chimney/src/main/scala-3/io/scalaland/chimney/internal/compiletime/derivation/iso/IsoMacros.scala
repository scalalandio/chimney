package io.scalaland.chimney.internal.compiletime.derivation.iso

import io.scalaland.chimney.dsl.IsoDefinition
import io.scalaland.chimney.internal.compiletime.PlatformBridge
import io.scalaland.chimney.internal.compiletime.derivation.transformer.{Derivation, Gateway}
import io.scalaland.chimney.Iso
import io.scalaland.chimney.internal.runtime

import scala.quoted.{Expr, Quotes, Type}

final class IsoMacros(q: Quotes) extends PlatformBridge(q) with Derivation with Gateway {

  import quotes.*, quotes.reflect.*

  def deriveIsoWithConfig[
      First: Type,
      Second: Type,
      FirstOverrides <: runtime.TransformerOverrides: Type,
      SecondOverrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      id: Expr[IsoDefinition[First, Second, FirstOverrides, SecondOverrides, Flags]]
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
}

object IsoMacros {

  final def deriveIsoWithConfig[
      First: Type,
      Second: Type,
      FirstOverrides <: runtime.TransformerOverrides: Type,
      SecondOverrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      id: Expr[IsoDefinition[First, Second, FirstOverrides, SecondOverrides, Flags]]
  )(using quotes: Quotes): Expr[Iso[First, Second]] =
    new IsoMacros(quotes)
      .deriveIsoWithConfig[First, Second, FirstOverrides, SecondOverrides, Flags, ImplicitScopeFlags](id)
}
