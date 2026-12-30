package io.scalaland.chimney

import hearth.{CrossMacro, CrossMacroBundle}
import io.scalaland.chimney.internal.compiletime.derivation.transformer.TransformerCompanionMacros

private[chimney] trait CodecCompanionPlatform { this: Codec.type =>

  /** Provides [[io.scalaland.chimney.Codec]] derived with the default settings.
    *
    * When transformation can't be derived, it results with compilation error.
    *
    * @tparam Domain
    *   type of domain value
    * @tparam Dto
    *   type of DTO value
    * @return
    *   [[io.scalaland.chimney.Codec]] type class definition
    *
    * @since 1.2.0
    */
  @CrossMacro
  def derive[Domain, Dto]: Codec[Domain, Dto] =
    CrossMacroBundle[TransformerCompanionMacros](_.deriveCodecWithDefaults[Domain, Dto])
}
