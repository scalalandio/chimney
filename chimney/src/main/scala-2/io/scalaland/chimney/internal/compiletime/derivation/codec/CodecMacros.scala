package io.scalaland.chimney.internal.compiletime.derivation.codec

import io.scalaland.chimney.dsl
import io.scalaland.chimney.Codec
import io.scalaland.chimney.internal.compiletime.PlatformBridge
import io.scalaland.chimney.internal.compiletime.derivation.transformer.{Derivation, Gateway}
import io.scalaland.chimney.internal.runtime

import scala.reflect.macros.blackbox

final class CodecMacros(ctx: blackbox.Context) extends PlatformBridge(ctx) with Derivation with Gateway {

  import c.universe.{internal as _, Transformer as _, *}

  def deriveCodecWithConfig[
      Domain: WeakTypeTag,
      Dto: WeakTypeTag,
      EncodeOverrides <: runtime.TransformerOverrides: WeakTypeTag,
      DecodeOverrides <: runtime.TransformerOverrides: WeakTypeTag,
      InstanceFlags <: runtime.TransformerFlags: WeakTypeTag,
      ImplicitScopeFlags <: runtime.TransformerFlags: WeakTypeTag
  ](
      tc: Expr[io.scalaland.chimney.dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[Codec[Domain, Dto]] = {
    val codec = c.Expr[Codec[Domain, Dto]](
      q"""
        io.scalaland.chimney.Codec[${Type[Domain]}, ${Type[Dto]}](
          encode = ${deriveTotalTransformer[
          Domain,
          Dto,
          EncodeOverrides,
          InstanceFlags,
          ImplicitScopeFlags
        ](
          // Called by CodecDefinition => prefix is CodecDefinition
          c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](q"${c.prefix.tree}.encode.runtimeData")
        )},
          decode = ${derivePartialTransformer[
          Dto,
          Domain,
          DecodeOverrides,
          InstanceFlags,
          ImplicitScopeFlags
        ](
          // Called by CodecDefinition => prefix is CodecDefinition
          c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](q"${c.prefix.tree}.decode.runtimeData")
        )}
        )
        """
    )
    c.Expr[Codec[Domain, Dto]](q"{ ${Expr.suppressUnused(tc)}; $codec }")
  }
}
