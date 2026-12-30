package io.scalaland.chimney

import hearth.{CrossMacro, CrossMacroBundle}
import io.scalaland.chimney.internal.compiletime.derivation.transformer.TransformerCompanionMacros

private[chimney] trait TransformerCompanionPlatform { this: Transformer.type =>

  /** Provides [[io.scalaland.chimney.Transformer]] derived with the default settings.
    *
    * When transformation can't be derived, it results with compilation error.
    *
    * @tparam From
    *   type of input value
    * @tparam To
    *   type of output value
    * @return
    *   [[io.scalaland.chimney.Transformer]] type class instance
    *
    * @since 0.2.0
    */
  @CrossMacro
  implicit def derive[From, To]: Transformer[From, To] =
    CrossMacroBundle[TransformerCompanionMacros](_.deriveTotalTransformerWithDefaults[From, To])
}
