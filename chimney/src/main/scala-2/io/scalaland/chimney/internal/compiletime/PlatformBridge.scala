package io.scalaland.chimney.internal.compiletime

/** Scala 2 entrypoint of the macro cake: concrete macro bundles extend this class. */
abstract private[compiletime] class PlatformBridge(val c: scala.reflect.macros.blackbox.Context)
    extends hearth.MacroCommonsScala2
    with ChimneyDefinitions
