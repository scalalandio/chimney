package io.scalaland.chimney.dsl

import hearth.{CrossMacro, CrossMacroBundle}

import io.scalaland.chimney.internal.compiletime.dsl.PartialTransformerDefinitionForAllMacros
import io.scalaland.chimney.internal.runtime.{
  ChimneySelector,
  IsFunction,
  Path,
  TransformerFlags,
  TransformerOverrides,
  WithRuntimeDataStore
}
import io.scalaland.chimney.partial

/** Scoped builder for defining overrides that apply to all matching `[FromMatch, ToMatch]` derivations.
  *
  * @tparam From
  *   type of top-level input value
  * @tparam To
  *   type of top-level output value
  * @tparam Overrides
  *   type-level encoded config
  * @tparam Flags
  *   type-level encoded flags
  * @tparam FromMatch
  *   source type to match in recursive derivations
  * @tparam ToMatch
  *   target type to match in recursive derivations
  *
  * @since 1.10.0
  */
final class PartialTransformerDefinitionForAll[
    From,
    To,
    Overrides <: TransformerOverrides,
    Flags <: TransformerFlags,
    FromMatch,
    ToMatch
](
    val runtimeData: TransformerDefinitionCommons.RuntimeDataStore
) extends WithRuntimeDataStore {

  /** Use the `selectorFrom` field in `FromMatch` to obtain the value of the `selectorTo` field in `ToMatch`.
    *
    * @since 1.10.0
    */
  @CrossMacro
  def withFieldRenamed[T, U](
      selectorFrom: ChimneySelector ?=> FromMatch => T,
      selectorTo: ChimneySelector ?=> ToMatch => U
  ): PartialTransformerDefinition[From, To, ? <: TransformerOverrides, Flags] =
    CrossMacroBundle[PartialTransformerDefinitionForAllMacros].whitebox(
      _.withFieldRenamed[From, To, Overrides, Flags, FromMatch, ToMatch, T, U](this, selectorFrom, selectorTo)
    )

  /** Use the `value` provided here for the field picked using `selector`.
    *
    * @since 1.10.0
    */
  @CrossMacro
  def withFieldConst[T, U](selector: ChimneySelector ?=> ToMatch => T, value: U)(using
      ev: U <:< T
  ): PartialTransformerDefinition[From, To, ? <: TransformerOverrides, Flags] =
    CrossMacroBundle[PartialTransformerDefinitionForAllMacros].whitebox(
      _.withFieldConst[From, To, Overrides, Flags, FromMatch, ToMatch, T, U](this, selector, value)(ev)
    )

  /** Use the function `f` to compute the value of the field picked using `selector`.
    *
    * @since 1.10.0
    */
  @CrossMacro
  def withFieldComputed[T, U](selector: ChimneySelector ?=> ToMatch => T, f: FromMatch => U)(using
      ev: U <:< T
  ): PartialTransformerDefinition[From, To, ? <: TransformerOverrides, Flags] =
    CrossMacroBundle[PartialTransformerDefinitionForAllMacros].whitebox(
      _.withFieldComputed[From, To, Overrides, Flags, FromMatch, ToMatch, T, U](this, selector, f)(ev)
    )

  /** Use the function `f` to compute the partial result for the field picked using `selector`.
    *
    * @since 1.10.0
    */
  @CrossMacro
  def withFieldComputedPartial[T, U](selector: ChimneySelector ?=> ToMatch => T, f: FromMatch => partial.Result[U])(
      using ev: U <:< T
  ): PartialTransformerDefinition[From, To, ? <: TransformerOverrides, Flags] =
    CrossMacroBundle[PartialTransformerDefinitionForAllMacros].whitebox(
      _.withFieldComputedPartial[From, To, Overrides, Flags, FromMatch, ToMatch, T, U](this, selector, f)(ev)
    )

  private[chimney] def addOverride(overrideData: Any): this.type =
    new PartialTransformerDefinitionForAll[From, To, Overrides, Flags, FromMatch, ToMatch](
      runtimeData.prepended(overrideData)
    )
      .asInstanceOf[this.type]
}
