package io.scalaland.chimney.internal.compiletime.derivation.patcher

import io.scalaland.chimney.{dsl, Patcher}
import io.scalaland.chimney.internal.runtime

/** The Scala 2 implementation of the derivations of [[PatcherMacros]] configured by the DSL. */
private[compiletime] trait PatcherDerivationPlatform {
  this: hearth.MacroCommonsScala2 & Derivation & Gateway =>

  import c.universe.{internal as _, Transformer as _, *}

  def derivePatchWithConfig[
      A: WeakTypeTag,
      Patch: WeakTypeTag,
      Overrides <: runtime.PatcherOverrides: WeakTypeTag,
      Flags <: runtime.PatcherFlags: WeakTypeTag,
      ImplicitScopeFlags <: runtime.PatcherFlags: WeakTypeTag
  ](
      dslValue: Expr[dsl.PatcherUsing[A, Patch, Overrides, Flags]],
      pc: Expr[io.scalaland.chimney.dsl.PatcherConfiguration[ImplicitScopeFlags]]
  ): c.Expr[A] = {
    val result: Option[c.Expr[A]] = analyzeRuntimeDataChain(dslValue.tree) match {
      case RuntimeDataChain.EmptyBase(data, baseConstructorArgs) =>
        baseConstructorArgs.collect {
          case args if args.sizeIs >= 2 =>
            val rds =
              if (data.nonEmpty)
                c.Expr[dsl.PatcherDefinitionCommons.RuntimeDataStore](
                  q"_root_.io.scalaland.chimney.internal.runtime.RuntimeDataStore.wrap(_root_.scala.Array[Any](..$data))"
                )
              else
                c.Expr[dsl.PatcherDefinitionCommons.RuntimeDataStore](
                  q"_root_.io.scalaland.chimney.internal.runtime.RuntimeDataStore.empty"
                )
            val body = derivePatcherResult[A, Patch, Overrides, Flags, ImplicitScopeFlags](
              obj = c.Expr[A](args(0)),
              patch = c.Expr[Patch](args(1)),
              runtimeDataStore = rds
            )
            c.Expr[A](q"{ ${Expr.suppressUnused(pc)}; $body }")
        }
      case RuntimeDataChain.OpaqueBase(bt, data) =>
        val baseName = TermName(c.freshName("chainBase"))
        val rds =
          if (data.nonEmpty)
            c.Expr[dsl.PatcherDefinitionCommons.RuntimeDataStore](
              q"$baseName.pd.runtimeData.prependedAll(_root_.scala.Array[Any](..$data))"
            )
          else
            c.Expr[dsl.PatcherDefinitionCommons.RuntimeDataStore](q"$baseName.pd.runtimeData")
        val body = derivePatcherResult[A, Patch, Overrides, Flags, ImplicitScopeFlags](
          obj = c.Expr[A](q"$baseName.obj"),
          patch = c.Expr[Patch](q"$baseName.objPatch"),
          runtimeDataStore = rds
        )
        Some(c.Expr[A](q"{ val $baseName = $bt; ${Expr.suppressUnused(pc)}; $body }"))
    }
    result.getOrElse(
      cacheDefinition(dslValue) { pu =>
        val body = derivePatcherResult[A, Patch, Overrides, Flags, ImplicitScopeFlags](
          obj = c.Expr[A](q"$pu.obj"),
          patch = c.Expr[Patch](q"$pu.objPatch"),
          runtimeDataStore = c.Expr[dsl.PatcherDefinitionCommons.RuntimeDataStore](q"$pu.pd.runtimeData")
        )
        c.Expr[A](q"{ ${Expr.suppressUnused(pc)}; $body }")
      }
    )
  }

  def derivePatcherWithConfig[
      A: WeakTypeTag,
      Patch: WeakTypeTag,
      Overrides <: runtime.PatcherOverrides: WeakTypeTag,
      InstanceFlags <: runtime.PatcherFlags: WeakTypeTag,
      ImplicitScopeFlags <: runtime.PatcherFlags: WeakTypeTag
  ](
      dslValue: Expr[dsl.PatcherDefinition[A, Patch, Overrides, InstanceFlags]],
      pc: Expr[io.scalaland.chimney.dsl.PatcherConfiguration[ImplicitScopeFlags]]
  ): Expr[Patcher[A, Patch]] = {
    val rds: c.Expr[dsl.PatcherDefinitionCommons.RuntimeDataStore] = analyzeRuntimeDataChain(dslValue.tree) match {
      case RuntimeDataChain.EmptyBase(data, _) if data.nonEmpty =>
        c.Expr[dsl.PatcherDefinitionCommons.RuntimeDataStore](
          q"_root_.io.scalaland.chimney.internal.runtime.RuntimeDataStore.wrap(_root_.scala.Array[Any](..$data))"
        )
      case _: RuntimeDataChain.EmptyBase =>
        c.Expr[dsl.PatcherDefinitionCommons.RuntimeDataStore](
          q"_root_.io.scalaland.chimney.internal.runtime.RuntimeDataStore.empty"
        )
      case RuntimeDataChain.OpaqueBase(bt, data) if data.nonEmpty =>
        c.Expr[dsl.PatcherDefinitionCommons.RuntimeDataStore](
          q"$bt.runtimeData.prependedAll(_root_.scala.Array[Any](..$data))"
        )
      case _ =>
        c.Expr[dsl.PatcherDefinitionCommons.RuntimeDataStore](q"${dslValue.tree}.runtimeData")
    }
    val body = derivePatcher[A, Patch, Overrides, InstanceFlags, ImplicitScopeFlags](rds)
    c.Expr[Patcher[A, Patch]](q"{ ${Expr.suppressUnused(pc)}; $body }")
  }
}
