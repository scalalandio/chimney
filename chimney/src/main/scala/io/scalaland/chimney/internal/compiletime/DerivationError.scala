package io.scalaland.chimney.internal.compiletime

/** Gathers all possible derivation errors in a single type.
  *
  * Extends a stackless `Exception` so instances can travel inside MIO's `MErrors` (`NonEmptyVector[Throwable]`) - the
  * `message` only serves debugging; user-facing rendering goes through [[DerivationError.printErrors]], which is pinned
  * (tests assert on the exact output).
  */
sealed abstract class DerivationError(message: String) extends Exception(message, null, false, false)
object DerivationError {

  final case class MacroException(exception: Throwable)
      extends DerivationError(s"macro expansion thrown exception!: $exception")
  final case class NotYetImplemented(what: String)
      extends DerivationError(s"derivation failed because functionality $what is not yet implemented!")
  final case class TransformerError(transformerDerivationError: TransformerDerivationError)
      extends DerivationError(transformerDerivationError.toString)
  final case class PatcherError(patcherDerivationError: PatcherDerivationError)
      extends DerivationError(patcherDerivationError.toString)
  final case class PolicyViolation(message: String) extends DerivationError(message)

  /** Classifies an arbitrary `Throwable` caught by MIO as a [[DerivationError]] before rendering. */
  def fromThrowable(error: Throwable): DerivationError = error match {
    case derivationError: DerivationError => derivationError
    case _                                => MacroException(error)
  }

  /** Renders MIO's raw errors - classifies each `Throwable` (see [[fromThrowable]]) before printing. */
  def printErrors(errors: hearth.fp.effect.MErrors): String = printErrors(errors.toVector.map(fromThrowable))

  def printErrors(derivationErrors: Seq[DerivationError]): String =
    derivationErrors
      .collectFirst {
        case PolicyViolation(message) =>
          message.linesIterator.map("  " + _).mkString("\n")
        case MacroException(exception) =>
          // Hearth reports a StackOverflowError wrapped in a new one created after the stack unwound, so only the
          // original one shows the recursion that overflowed.
          val thrownAt = exception match {
            case _: StackOverflowError if exception.getCause != null => exception.getCause
            case _                                                   => exception
          }
          val stackTrace =
            thrownAt.getStackTrace.view
              .take(10)
              .map(ste => s"  \t${Console.RED}$ste${Console.RESET}")
              .mkString("\n") + s"\n  \t${Console.RED}...${Console.RESET}"
          exception match {
            case _: StackOverflowError =>
              s"  macro expansion thrown StackOverflow - usually it's a sign that JVM need larger Stack. Increase it with e.g. -Xss64m passed to JVM!: $exception:\n$stackTrace"
            case _ =>
              s"  macro expansion thrown exception!: $exception:\n$stackTrace"
          }
        case NotYetImplemented(what) =>
          s"  derivation failed because functionality $what is not yet implemented!"
      }
      .getOrElse {
        val transformerErrors = derivationErrors.collect { case TransformerError(transformerDerivationError) =>
          transformerDerivationError
        }
        val patcherErrors = derivationErrors.collect { case PatcherError(patcherDerivationError) =>
          patcherDerivationError
        }

        (transformerErrors, patcherErrors) match {
          case (Seq(), Seq()) =>
            ""
          case (tErrs, Seq()) =>
            TransformerDerivationError.printErrors(tErrs)
          case (Seq(), pErrs) =>
            PatcherDerivationError.printErrors(pErrs)
          case (tErrs, pErrs) =>
            TransformerDerivationError.printErrors(tErrs) ++ "\n" ++ PatcherDerivationError.printErrors(pErrs)
        }
      }
}
