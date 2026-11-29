package io.scalaland.chimney.fixtures

import io.scalaland.chimney.dsl.*

object issue998 {

  private[chimney] enum Color {
    case Red, Blue
  }

  private[chimney] enum ColorDto {
    case Red, Blue

    // derived inside the enum, like in the original report
    def toDomain: Color = this.into[Color].transform
  }

  private enum Secret {
    case Hidden, Shown
  }

  private enum SecretDto {
    case Hidden, Shown
  }

  // derived where the private enums are accessible, but outside of them
  def secretRoundTrip(shown: Boolean): String =
    (if shown then SecretDto.Shown else SecretDto.Hidden).transformInto[Secret].transformInto[SecretDto].toString
}
