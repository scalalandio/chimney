package io.scalaland.chimney.internal.compiletime.datatypes

import io.scalaland.chimney.internal.compiletime.ChimneyDefinitions

private[compiletime] trait SealedHierarchies { this: ChimneyDefinitions & hearth.MacroCommons =>

  /** Matches sealed types (incl. Scala 3 enums) and Java enums.
    *
    * Hearth's `Enum` describes also Scala's `Enumeration`s and Scala 3's union types, which are not supported by the
    * rules yet.
    */
  protected object SealedHierarchy {

    def unapply[A](tpe: Type[A]): Option[Enum[A]] = if (tpe.isSealed || tpe.isJavaEnum) Enum.unapply(tpe) else None
  }

  implicit final protected class SealedHierarchyOps[A](private val enumm: Enum[A]) {

    /** Subtypes are matched by name between hierarchies of different nesting, so only the leaves are considered.
      *
      * A sealed class that is not abstract is one of its own leaves, it should be handled as if it was not sealed (or
      * the derivation would never end).
      */
    def leafCases: Enum.Cases[A] = enumm.cases.expandAll.withRemainders(_ => Enum.RemainderPolicy.Handle)
    def leaves: List[Enum.Case.Subtype[A]] = leafCases.subtypes
  }
}
