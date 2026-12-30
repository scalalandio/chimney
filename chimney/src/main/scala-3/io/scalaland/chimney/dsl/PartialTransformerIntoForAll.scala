package io.scalaland.chimney.dsl

import hearth.{CrossMacro, CrossMacroBundle}

import io.scalaland.chimney.internal.compiletime.dsl.PartialTransformerIntoForAllMacros
import io.scalaland.chimney.internal.runtime.{
  ChimneySelector,
  Path,
  TransformerFlags,
  TransformerOverrides,
  WithRuntimeDataStore
}
import io.scalaland.chimney.partial

/** Scoped builder for defining overrides that apply to all matching `[FromMatch, ToMatch]` derivations, used with
  * `.intoPartial[To]` syntax.
  *
  * @since 1.10.0
  */
final class PartialTransformerIntoForAll[
    From,
    To,
    Overrides <: TransformerOverrides,
    Flags <: TransformerFlags,
    FromMatch,
    ToMatch
](
    val source: From,
    val td: PartialTransformerDefinition[From, To, Overrides, Flags]
) extends WithRuntimeDataStore {

  /** Use the `selectorFrom` field in `FromMatch` to obtain the value of the `selectorTo` field in `ToMatch`.
    *
    * @since 1.10.0
    */
  @CrossMacro
  def withFieldRenamed[T, U](
      selectorFrom: ChimneySelector ?=> FromMatch => T,
      selectorTo: ChimneySelector ?=> ToMatch => U
  ): PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags] =
    CrossMacroBundle[PartialTransformerIntoForAllMacros].whitebox(
      _.withFieldRenamed[From, To, Overrides, Flags, FromMatch, ToMatch, T, U](this, selectorFrom, selectorTo)
    )

  /** Use the `value` provided here for the field picked using `selector`.
    *
    * @since 1.10.0
    */
  @CrossMacro
  def withFieldConst[T, U](selector: ChimneySelector ?=> ToMatch => T, value: U)(using
      ev: U <:< T
  ): PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags] =
    CrossMacroBundle[PartialTransformerIntoForAllMacros].whitebox(
      _.withFieldConst[From, To, Overrides, Flags, FromMatch, ToMatch, T, U](this, selector, value)(ev)
    )

  /** Use the function `f` to compute the value of the field picked using `selector`.
    *
    * @since 1.10.0
    */
  @CrossMacro
  def withFieldComputed[T, U](selector: ChimneySelector ?=> ToMatch => T, f: FromMatch => U)(using
      ev: U <:< T
  ): PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags] =
    CrossMacroBundle[PartialTransformerIntoForAllMacros].whitebox(
      _.withFieldComputed[From, To, Overrides, Flags, FromMatch, ToMatch, T, U](this, selector, f)(ev)
    )

  /** Use the function `f` to compute the partial result for the field picked using `selector`.
    *
    * @since 1.10.0
    */
  @CrossMacro
  def withFieldComputedPartial[T, U](selector: ChimneySelector ?=> ToMatch => T, f: FromMatch => partial.Result[U])(
      using ev: U <:< T
  ): PartialTransformerInto[From, To, ? <: TransformerOverrides, Flags] =
    CrossMacroBundle[PartialTransformerIntoForAllMacros].whitebox(
      _.withFieldComputedPartial[From, To, Overrides, Flags, FromMatch, ToMatch, T, U](this, selector, f)(ev)
    )

  val runtimeData: TransformerDefinitionCommons.RuntimeDataStore = td.runtimeData

  private[chimney] def addOverride(overrideData: Any): this.type =
    new PartialTransformerIntoForAll(source, td.addOverride(overrideData)).asInstanceOf[this.type]
}
