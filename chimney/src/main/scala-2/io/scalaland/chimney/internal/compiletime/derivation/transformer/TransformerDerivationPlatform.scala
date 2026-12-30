package io.scalaland.chimney.internal.compiletime.derivation.transformer

import io.scalaland.chimney.dsl
import io.scalaland.chimney.{Codec, Iso, PartialTransformer, Transformer}
import io.scalaland.chimney.internal.runtime
import io.scalaland.chimney.partial

/** The Scala 2 implementation of the derivations of [[TransformerMacros]] configured by the DSL. */
private[compiletime] trait TransformerDerivationPlatform {
  this: hearth.MacroCommonsScala2 & Derivation & Gateway =>

  import c.universe.{internal as _, Transformer as _, *}

  def deriveTotalTransformationWithConfig[
      From: WeakTypeTag,
      To: WeakTypeTag,
      Overrides <: runtime.TransformerOverrides: WeakTypeTag,
      InstanceFlags <: runtime.TransformerFlags: WeakTypeTag,
      ImplicitScopeFlags <: runtime.TransformerFlags: WeakTypeTag
  ](
      dslValue: Expr[dsl.TransformerInto[From, To, Overrides, InstanceFlags]],
      tc: Expr[io.scalaland.chimney.dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[To] =
    flattenedTransformationResult[From, To, Overrides, InstanceFlags, ImplicitScopeFlags](dslValue.tree, tc)(
      deriveTotalTransformationResult[From, To, Overrides, InstanceFlags, ImplicitScopeFlags](_, _)
    ).getOrElse(
      cacheDefinition(dslValue) { ti =>
        val body = deriveTotalTransformationResult[From, To, Overrides, InstanceFlags, ImplicitScopeFlags](
          src = c.Expr[From](q"$ti.source"),
          runtimeDataStore = c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](q"$ti.td.runtimeData")
        )
        c.Expr[To](q"{ ${Expr.suppressUnused(tc)}; $body }")
      }
    )

  def deriveTotalTransformerWithConfig[
      From: WeakTypeTag,
      To: WeakTypeTag,
      Overrides <: runtime.TransformerOverrides: WeakTypeTag,
      InstanceFlags <: runtime.TransformerFlags: WeakTypeTag,
      ImplicitScopeFlags <: runtime.TransformerFlags: WeakTypeTag
  ](
      dslValue: Expr[dsl.TransformerDefinition[From, To, Overrides, InstanceFlags]],
      tc: Expr[io.scalaland.chimney.dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[Transformer[From, To]] = {
    val rds = flattenedDefinitionRDS(dslValue.tree, q"${dslValue.tree}.runtimeData")
    val body = deriveTotalTransformer[From, To, Overrides, InstanceFlags, ImplicitScopeFlags](rds)
    c.Expr[Transformer[From, To]](q"{ ${Expr.suppressUnused(tc)}; $body }")
  }

  def derivePartialTransformationWithConfig[
      From: WeakTypeTag,
      To: WeakTypeTag,
      Overrides <: runtime.TransformerOverrides: WeakTypeTag,
      InstanceFlags <: runtime.TransformerFlags: WeakTypeTag,
      ImplicitScopeFlags <: runtime.TransformerFlags: WeakTypeTag
  ](
      dslValue: Expr[dsl.PartialTransformerInto[From, To, Overrides, InstanceFlags]],
      tc: Expr[io.scalaland.chimney.dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[partial.Result[To]] =
    flattenedPartialTransformationResult[From, To, Overrides, InstanceFlags, ImplicitScopeFlags](
      dslValue.tree,
      tc,
      failFast = c.Expr[Boolean](q"false")
    )(
      derivePartialTransformationResult[From, To, Overrides, InstanceFlags, ImplicitScopeFlags](_, _, _)
    ).getOrElse(
      cacheDefinition(dslValue) { pti =>
        val body = derivePartialTransformationResult[From, To, Overrides, InstanceFlags, ImplicitScopeFlags](
          src = c.Expr[From](q"$pti.source"),
          failFast = c.Expr[Boolean](q"false"),
          runtimeDataStore = c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](q"$pti.td.runtimeData")
        )
        c.Expr[partial.Result[To]](q"{ ${Expr.suppressUnused(tc)}; $body }")
      }
    )

  def derivePartialTransformationWithConfigFailFast[
      From: WeakTypeTag,
      To: WeakTypeTag,
      Overrides <: runtime.TransformerOverrides: WeakTypeTag,
      InstanceFlags <: runtime.TransformerFlags: WeakTypeTag,
      ImplicitScopeFlags <: runtime.TransformerFlags: WeakTypeTag
  ](
      dslValue: Expr[dsl.PartialTransformerInto[From, To, Overrides, InstanceFlags]],
      tc: Expr[io.scalaland.chimney.dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[partial.Result[To]] =
    flattenedPartialTransformationResult[From, To, Overrides, InstanceFlags, ImplicitScopeFlags](
      dslValue.tree,
      tc,
      failFast = c.Expr[Boolean](q"true")
    )(
      derivePartialTransformationResult[From, To, Overrides, InstanceFlags, ImplicitScopeFlags](_, _, _)
    ).getOrElse(
      cacheDefinition(dslValue) { pti =>
        val body = derivePartialTransformationResult[From, To, Overrides, InstanceFlags, ImplicitScopeFlags](
          src = c.Expr[From](q"$pti.source"),
          failFast = c.Expr[Boolean](q"true"),
          runtimeDataStore = c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](q"$pti.td.runtimeData")
        )
        c.Expr[partial.Result[To]](q"{ ${Expr.suppressUnused(tc)}; $body }")
      }
    )

  def derivePartialTransformerWithConfig[
      From: WeakTypeTag,
      To: WeakTypeTag,
      Overrides <: runtime.TransformerOverrides: WeakTypeTag,
      InstanceFlags <: runtime.TransformerFlags: WeakTypeTag,
      ImplicitScopeFlags <: runtime.TransformerFlags: WeakTypeTag
  ](
      dslValue: Expr[dsl.PartialTransformerDefinition[From, To, Overrides, InstanceFlags]],
      tc: Expr[io.scalaland.chimney.dsl.TransformerConfiguration[ImplicitScopeFlags]]
  ): Expr[PartialTransformer[From, To]] = {
    val rds = flattenedDefinitionRDS(dslValue.tree, q"${dslValue.tree}.runtimeData")
    val body = derivePartialTransformer[From, To, Overrides, InstanceFlags, ImplicitScopeFlags](rds)
    c.Expr[PartialTransformer[From, To]](q"{ ${Expr.suppressUnused(tc)}; $body }")
  }

  private def flattenedDefinitionRDS(
      prefix: c.Tree,
      fallback: => c.universe.Tree
  ): c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore] =
    analyzeRuntimeDataChain(prefix) match {
      case RuntimeDataChain.EmptyBase(data, _) if data.nonEmpty =>
        c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](
          q"_root_.io.scalaland.chimney.internal.runtime.RuntimeDataStore.wrap(_root_.scala.Array[Any](..$data))"
        )
      case _: RuntimeDataChain.EmptyBase =>
        c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](
          q"_root_.io.scalaland.chimney.internal.runtime.RuntimeDataStore.empty"
        )
      case RuntimeDataChain.OpaqueBase(bt, data) if data.nonEmpty =>
        c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](
          q"$bt.runtimeData.prependedAll(_root_.scala.Array[Any](..$data))"
        )
      case _ =>
        c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](fallback)
    }

  private def flattenedTransformationResult[
      From: WeakTypeTag,
      To: WeakTypeTag,
      Overrides <: runtime.TransformerOverrides: WeakTypeTag,
      InstanceFlags <: runtime.TransformerFlags: WeakTypeTag,
      ImplicitScopeFlags <: runtime.TransformerFlags: WeakTypeTag
  ](prefix: c.Tree, tc: Expr[io.scalaland.chimney.dsl.TransformerConfiguration[ImplicitScopeFlags]])(
      derive: (Expr[From], Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore]) => Expr[To]
  ): Option[Expr[To]] =
    analyzeRuntimeDataChain(prefix) match {
      case RuntimeDataChain.EmptyBase(data, baseConstructorArgs) =>
        baseConstructorArgs.flatMap(_.headOption).map { sourceTree =>
          val rds =
            if (data.nonEmpty)
              c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](
                q"_root_.io.scalaland.chimney.internal.runtime.RuntimeDataStore.wrap(_root_.scala.Array[Any](..$data))"
              )
            else
              c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](
                q"_root_.io.scalaland.chimney.internal.runtime.RuntimeDataStore.empty"
              )
          val body = derive(c.Expr[From](sourceTree), rds)
          c.Expr[To](q"{ ${Expr.suppressUnused(tc)}; $body }")
        }
      case RuntimeDataChain.OpaqueBase(bt, data) =>
        val baseName = TermName(c.freshName("chainBase"))
        val rds =
          if (data.nonEmpty)
            c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](
              q"$baseName.td.runtimeData.prependedAll(_root_.scala.Array[Any](..$data))"
            )
          else
            c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](q"$baseName.td.runtimeData")
        val body = derive(c.Expr[From](q"$baseName.source"), rds)
        Some(c.Expr[To](q"{ val $baseName = $bt; ${Expr.suppressUnused(tc)}; $body }"))
    }

  private def flattenedPartialTransformationResult[
      From: WeakTypeTag,
      To: WeakTypeTag,
      Overrides <: runtime.TransformerOverrides: WeakTypeTag,
      InstanceFlags <: runtime.TransformerFlags: WeakTypeTag,
      ImplicitScopeFlags <: runtime.TransformerFlags: WeakTypeTag
  ](
      prefix: c.Tree,
      tc: Expr[io.scalaland.chimney.dsl.TransformerConfiguration[ImplicitScopeFlags]],
      failFast: Expr[Boolean]
  )(
      derive: (Expr[From], Expr[Boolean], Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore]) => Expr[
        partial.Result[To]
      ]
  ): Option[Expr[partial.Result[To]]] =
    analyzeRuntimeDataChain(prefix) match {
      case RuntimeDataChain.EmptyBase(data, baseConstructorArgs) =>
        baseConstructorArgs.flatMap(_.headOption).map { sourceTree =>
          val rds =
            if (data.nonEmpty)
              c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](
                q"_root_.io.scalaland.chimney.internal.runtime.RuntimeDataStore.wrap(_root_.scala.Array[Any](..$data))"
              )
            else
              c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](
                q"_root_.io.scalaland.chimney.internal.runtime.RuntimeDataStore.empty"
              )
          val body = derive(c.Expr[From](sourceTree), failFast, rds)
          c.Expr[partial.Result[To]](q"{ ${Expr.suppressUnused(tc)}; $body }")
        }
      case RuntimeDataChain.OpaqueBase(bt, data) =>
        val baseName = TermName(c.freshName("chainBase"))
        val rds =
          if (data.nonEmpty)
            c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](
              q"$baseName.td.runtimeData.prependedAll(_root_.scala.Array[Any](..$data))"
            )
          else
            c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](q"$baseName.td.runtimeData")
        val body = derive(c.Expr[From](q"$baseName.source"), failFast, rds)
        Some(c.Expr[partial.Result[To]](q"{ val $baseName = $bt; ${Expr.suppressUnused(tc)}; $body }"))
    }

  def deriveIsoWithConfig[
      First: WeakTypeTag,
      Second: WeakTypeTag,
      FirstOverrides <: runtime.TransformerOverrides: WeakTypeTag,
      SecondOverrides <: runtime.TransformerOverrides: WeakTypeTag,
      InstanceFlags <: runtime.TransformerFlags: WeakTypeTag,
      ImplicitScopeFlags <: runtime.TransformerFlags: WeakTypeTag
  ](
      dslValue: Expr[dsl.IsoDefinition[First, Second, FirstOverrides, SecondOverrides, InstanceFlags]],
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
          c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](q"${dslValue.tree}.first.runtimeData")
        )},
          second = ${deriveTotalTransformer[
          Second,
          First,
          SecondOverrides,
          InstanceFlags,
          ImplicitScopeFlags
        ](
          c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](q"${dslValue.tree}.second.runtimeData")
        )}
          )
        """
    )
    c.Expr[Iso[First, Second]](q"{ ${Expr.suppressUnused(tc)}; $iso }")
  }

  def deriveCodecWithConfig[
      Domain: WeakTypeTag,
      Dto: WeakTypeTag,
      EncodeOverrides <: runtime.TransformerOverrides: WeakTypeTag,
      DecodeOverrides <: runtime.TransformerOverrides: WeakTypeTag,
      InstanceFlags <: runtime.TransformerFlags: WeakTypeTag,
      ImplicitScopeFlags <: runtime.TransformerFlags: WeakTypeTag
  ](
      dslValue: Expr[dsl.CodecDefinition[Domain, Dto, EncodeOverrides, DecodeOverrides, InstanceFlags]],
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
          c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](q"${dslValue.tree}.encode.runtimeData")
        )},
          decode = ${derivePartialTransformer[
          Dto,
          Domain,
          DecodeOverrides,
          InstanceFlags,
          ImplicitScopeFlags
        ](
          c.Expr[dsl.TransformerDefinitionCommons.RuntimeDataStore](q"${dslValue.tree}.decode.runtimeData")
        )}
        )
        """
    )
    c.Expr[Codec[Domain, Dto]](q"{ ${Expr.suppressUnused(tc)}; $codec }")
  }
}
