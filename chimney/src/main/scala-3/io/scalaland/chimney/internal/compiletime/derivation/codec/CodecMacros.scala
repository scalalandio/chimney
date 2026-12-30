package io.scalaland.chimney.internal.compiletime.derivation.codec

import io.scalaland.chimney.dsl.CodecDefinition
import io.scalaland.chimney.internal.compiletime.PlatformBridge
import io.scalaland.chimney.internal.compiletime.derivation.transformer.{Derivation, Gateway}
import io.scalaland.chimney.Codec
import io.scalaland.chimney.internal.runtime

import scala.quoted.{Expr, Quotes, Type}

final class CodecMacros(q: Quotes) extends PlatformBridge(q) with Derivation with Gateway {

  import quotes.*, quotes.reflect.*

  def deriveCodecWithConfig[
      Domain: Type,
      Dto: Type,
      EncodeOverrides <: runtime.TransformerOverrides: Type,
      DecodeOverrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      cd: Expr[CodecDefinition[Domain, Dto, EncodeOverrides, DecodeOverrides, Flags]]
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
}

object CodecMacros {

  final def deriveCodecWithConfig[
      Domain: Type,
      Dto: Type,
      EncodeOverrides <: runtime.TransformerOverrides: Type,
      DecodeOverrides <: runtime.TransformerOverrides: Type,
      Flags <: runtime.TransformerFlags: Type,
      ImplicitScopeFlags <: runtime.TransformerFlags: Type
  ](
      cd: Expr[CodecDefinition[Domain, Dto, EncodeOverrides, DecodeOverrides, Flags]]
  )(using quotes: Quotes): Expr[Codec[Domain, Dto]] =
    new CodecMacros(quotes)
      .deriveCodecWithConfig[Domain, Dto, EncodeOverrides, DecodeOverrides, Flags, ImplicitScopeFlags](cd)
}
