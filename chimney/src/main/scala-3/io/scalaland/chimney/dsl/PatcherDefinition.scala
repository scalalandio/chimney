package io.scalaland.chimney.dsl

import hearth.{CrossMacro, CrossMacroBundle}
import io.scalaland.chimney.internal.compiletime.derivation.patcher.PatcherMacros

import io.scalaland.chimney.Patcher
import io.scalaland.chimney.internal.compiletime.dsl.PatcherDefinitionMacros
import io.scalaland.chimney.internal.runtime.{
  ChimneySelector,
  PatcherFlags,
  PatcherOverrides,
  Path,
  WithRuntimeDataStore
}
import scala.annotation.nowarn

/** Allows customization of [[io.scalaland.chimney.Patcher]] derivation.
  *
  * @tparam A
  *   type of object to apply patch to
  * @tparam Patch
  *   type of patch object
  * @tparam Overrides
  *   type-level encoded config
  * @tparam Flags
  *   type-level encoded flags
  *
  * @since 0.8.0
  */
@nowarn("msg=unused implicit parameter")
final class PatcherDefinition[A, Patch, Overrides <: PatcherOverrides, Flags <: PatcherFlags](
    val runtimeData: PatcherDefinitionCommons.RuntimeDataStore
) extends PatcherFlagsDsl[[Flags1 <: PatcherFlags] =>> PatcherDefinition[A, Patch, Overrides, Flags1], Flags]
    with PatcherDefinitionCommons[
      [Overrides1 <: PatcherOverrides] =>> PatcherDefinition[A, Patch, Overrides1, Flags]
    ]
    with WithRuntimeDataStore {

  /** Use the `value` provided here for the field picked using the `selectorObj`.
    *
    * By default, if `Patch` is missing a field, the original `A`'s field value is taken.
    *
    * @see
    *   [[https://chimney.readthedocs.io/supported-patching/#updating-field-with-a-provided-value]] for more details
    *
    * @return
    *   [[io.scalaland.chimney.dsl.PatcherUsing]]
    *
    * @since 1.7.0
    */
  @CrossMacro
  def withFieldConst[T, U](selectorObj: ChimneySelector ?=> A => T, value: U)(using
      ev: U <:< T
  ): PatcherDefinition[A, Patch, ? <: PatcherOverrides, Flags] =
    CrossMacroBundle[PatcherDefinitionMacros].whitebox(
      _.withFieldConst[A, Patch, Overrides, Flags, T, U](this, selectorObj, value)(ev)
    )

  /** Use the function `f` to compute a value of the field picked using the `selectorObj`.
    *
    * By default, if `Patch` is missing a field, the original `A`'s field value is taken.
    *
    * @see
    *   [[https://chimney.readthedocs.io/supported-patching/#updating-field-with-a-computed-value]] for more details
    *
    * @tparam T
    *   type of patched value field
    * @tparam U
    *   type of computed value
    * @param selectorObj
    *   patched value field in `A`, defined like `_.name`
    * @param f
    *   function used to compute value of the target field
    * @return
    *   [[io.scalaland.chimney.dsl.PatcherUsing]]
    *
    * @since 1.7.0
    */
  @CrossMacro
  def withFieldComputed[T, U](selectorObj: ChimneySelector ?=> A => T, f: Patch => U)(using
      ev: U <:< T
  ): PatcherDefinition[A, Patch, ? <: PatcherOverrides, Flags] =
    CrossMacroBundle[PatcherDefinitionMacros].whitebox(
      _.withFieldComputed[A, Patch, Overrides, Flags, T, U](this, selectorObj, f)(ev)
    )

  /** Use the function `f` to compute a value of the field picked using the `selectorObj` from a value extracted with
    * `selectorPatch` as an input.
    *
    * By default, if `Patch` is missing a field, the original `A`'s field value is taken.
    *
    * @see
    *   [[https://chimney.readthedocs.io/supported-patching/#updating-field-with-a-computed-value]] for more details
    *
    * @tparam S
    *   type of patch field
    * @tparam T
    *   type of patched value field
    * @tparam U
    *   type of computed value
    * @param selectorPatch
    *   patch field in `Patch`, defined like `_.name`
    * @param selectorObj
    *   patched value field in `A`, defined like `_.name`
    * @param f
    *   function used to compute value of the target field
    * @return
    *   [[io.scalaland.chimney.dsl.PatcherUsing]]
    *
    * @since 1.7.0
    */
  @CrossMacro
  def withFieldComputedFrom[S, T, U](
      selectorPatch: ChimneySelector ?=> Patch => S
  )(selectorObj: ChimneySelector ?=> A => T, f: S => U)(using
      ev: U <:< T
  ): PatcherDefinition[A, Patch, ? <: PatcherOverrides, Flags] =
    CrossMacroBundle[PatcherDefinitionMacros].whitebox(
      _.withFieldComputedFrom[A, Patch, Overrides, Flags, S, T, U](this, selectorPatch)(selectorObj, f)(ev)
    )

  /** Mark `Patch`` field as expected to be ignored, so that the orignial value would be used.
    *
    * @see
    *   [[https://chimney.readthedocs.io/supported-patching/#ignoring-fields-in-patches]] for more details
    *
    * @tparam T
    *   type of patch field
    * @param selectorPatch
    *   patch field in `Patch`, defined like `_.originalName`
    * @return
    *   [[io.scalaland.chimney.dsl.PatcherUsing]]
    *
    * @since 1.7.0
    */
  @CrossMacro
  def withFieldIgnored[T](
      selectorPatch: ChimneySelector ?=> Patch => T
  ): PatcherDefinition[A, Patch, ? <: PatcherOverrides, Flags] =
    CrossMacroBundle[PatcherDefinitionMacros].whitebox(
      _.withFieldIgnored[A, Patch, Overrides, Flags, T](this, selectorPatch)
    )

  /** Define a flag only on some source value using the `selectorTo`, rather than globally.
    *
    * @see
    *   [[https://chimney.readthedocs.io/cookbook/#constraining-flags-to-a-specific-fieldsubtype]] for more details
    *
    * @tparam T
    *   type of the target field
    * @param selectorObj
    *   patched value field in `A`, defined like `_.name`
    * @return
    *   [[io.scalaland.chimney.dsl.PatcherPatchedValueFlagsDsl.OfPatcherDefinition]]
    *
    * @since 1.7.0
    */
  @CrossMacro
  def withPatchedValueFlag[T](
      selectorObj: ChimneySelector ?=> A => T
  ): PatcherPatchedValueFlagsDsl.OfPatcherDefinition[A, Patch, Overrides, Flags, ? <: Path] =
    CrossMacroBundle[PatcherDefinitionMacros].whitebox(
      _.withPatchedValueFlag[A, Patch, Overrides, Flags, T](this, selectorObj)
    )

  /** Build Patcher using current configuration.
    *
    * It runs macro that tries to derive instance of `Patcher[A, Patch]`. When transformation can't be derived, it
    * results with compilation error.
    *
    * @return
    *   [[io.scalaland.chimney.Patcher]] type class instance
    *
    * @since 0.8.0
    */
  @CrossMacro
  def buildPatcher[ImplicitScopeFlags <: PatcherFlags](using
      tc: PatcherConfiguration[ImplicitScopeFlags]
  ): Patcher[A, Patch] =
    CrossMacroBundle[PatcherMacros](_.derivePatcherWithConfig[A, Patch, Overrides, Flags, ImplicitScopeFlags](this, tc))

  private[chimney] def addOverride(overrideData: Any): this.type =
    new PatcherDefinition(runtimeData.prepended(overrideData)).asInstanceOf[this.type]
}
