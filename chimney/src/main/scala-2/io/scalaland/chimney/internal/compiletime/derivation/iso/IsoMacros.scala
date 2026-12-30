package io.scalaland.chimney.internal.compiletime.derivation.iso

import io.scalaland.chimney.dsl
import io.scalaland.chimney.Iso
import io.scalaland.chimney.internal.compiletime.PlatformBridge
import io.scalaland.chimney.internal.compiletime.derivation.transformer.{Derivation, Gateway}
import io.scalaland.chimney.internal.runtime

import scala.reflect.macros.blackbox

final class IsoMacros(ctx: blackbox.Context) extends PlatformBridge(ctx) with Derivation with Gateway {

  import c.universe.{internal as _, Transformer as _, *}

  def deriveIsoWithConfig[
      First: WeakTypeTag,
      Second: WeakTypeTag,
      FirstOverrides <: runtime.TransformerOverrides: WeakTypeTag,
      SecondOverrides <: runtime.TransformerOverrides: WeakTypeTag,
      InstanceFlags <: runtime.TransformerFlags: WeakTypeTag,
      ImplicitScopeFlags <: runtime.TransformerFlags: WeakTypeTag
  ](
      tc: Expr[io.scalaland.chimney.dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[Iso[First, Second]] = {
    val iso = c.Expr[Iso[First, Second]](
      q"""
        io.scalaland.chimney.Iso[${Type[First]}, ${Type[Second]}](
          first = ${deriveTotalTransformer[
          First,
          Second,
          FirstOverrides,
          InstanceFlags,
          ImplicitScopeFlags
        ](
          // Called by IsoDefinition => prefix is IsoDefinition
          c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](q"${c.prefix.tree}.first.runtimeData")
        )},
          second = ${deriveTotalTransformer[
          Second,
          First,
          SecondOverrides,
          InstanceFlags,
          ImplicitScopeFlags
        ](
          // Called by IsoDefinition => prefix is IsoDefinition
          c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](q"${c.prefix.tree}.second.runtimeData")
        )}
          )
        """
    )
    c.Expr[Iso[First, Second]](q"{ ${Expr.suppressUnused(tc)}; $iso }")
  }
}
