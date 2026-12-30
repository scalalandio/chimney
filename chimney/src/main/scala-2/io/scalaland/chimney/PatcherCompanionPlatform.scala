package io.scalaland.chimney

import hearth.{CrossMacro, CrossMacroBundle}
import io.scalaland.chimney.internal.compiletime.derivation.patcher.PatcherCompanionMacros

private[chimney] trait PatcherCompanionPlatform { this: Patcher.type =>

  /** Provides [[io.scalaland.chimney.Patcher]] instance for arbitrary types.
    *
    * @tparam A
    *   type of object to apply patch to
    * @tparam Patch
    *   type of patch object
    * @return
    *   [[io.scalaland.chimney.Patcher]] type class instance
    *
    * @since 0.2.0
    */
  @CrossMacro
  implicit def derive[A, Patch]: Patcher[A, Patch] =
    CrossMacroBundle[PatcherCompanionMacros](_.derivePatcherWithDefaults[A, Patch])
}
