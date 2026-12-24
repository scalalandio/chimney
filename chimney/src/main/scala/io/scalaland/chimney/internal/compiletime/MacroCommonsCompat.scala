package io.scalaland.chimney.internal.compiletime

/** Small helpers over Hearth's API used by the derivation engine, and workarounds for its limitations. */
private[compiletime] trait MacroCommonsCompat { this: hearth.MacroCommons =>

  /** Alias for Hearth's `??`. */
  final type ExistentialType = ??

  /** Alias for Hearth's `Expr_??`. */
  final type ExistentialExpr = Expr_??

  /** Emits an actual `.asInstanceOf[B]` cast in the generated code (unlike Hearth's `Expr.upcast[A, B]`, which is a
    * compile-time-verified widening with no runtime cast).
    *
    * Kept as a proper method with its own type parameters (helper-method pattern) so that the Scala 2 cross-quotes
    * expansion resolves `A`/`B` through `WeakTypeTag`s instead of path-dependent types.
    */
  protected def castToExpr[A: Type, B: Type](expr: Expr[A]): Expr[B] =
    Expr.quote {
      Expr.splice(expr).asInstanceOf[B]
    }

  /** `.asInstanceOfExpr[B]` syntax over [[castToExpr]]. */
  implicit final protected class CompatExprOps[A](private val expr: Expr[A]) {

    def asInstanceOfExpr[B](implicit A: Type[A], B: Type[B]): Expr[B] = castToExpr[A, B](expr)
  }

  /** `.asInstanceOfExpr[B]`/`.upcastToExprOf[B]` syntax on `Expr_??`. */
  implicit final protected class CompatExistentialExprOps(private val expr: Expr_??) {

    def asInstanceOfExpr[B: Type]: Expr[B] = {
      import expr.{Underlying as A, value as valueExpr}
      castToExpr[A, B](valueExpr)
    }

    def upcastToExprOf[B: Type]: Expr[B] = {
      import expr.{Underlying as A, value as valueExpr}
      valueExpr.upcast[B]
    }
  }

  /** Alias for `Environment.reportErrorAndAbort`. */
  protected def reportError(errors: String): Nothing = Environment.reportErrorAndAbort(errors)

  /** Alias for `Environment.XMacroSettings`. */
  protected def XMacroSettings: List[String] = Environment.XMacroSettings

  /** Extracts the value of a literal `String` singleton type (asserts on non-literal types). */
  implicit final protected class CompatTypeStringOps[S <: String](private val S: Type[S]) {

    def extractStringSingleton: String =
      Type.StringCodec.fromType(S).map(_.value).getOrElse {
        // $COVERAGE-OFF$should never happen unless someone mess around with type-level representation
        assertionFailed(s"Invalid string literal type: ${Type.prettyPrint(using S)}")
        // $COVERAGE-ON$
      }
  }

  /** Extracts an `object`'s singleton instance from its type.
    *
    * Hearth's `Type.ModuleCodec` type parameter is bounded by `Singleton`, which chimney's call sites (`M <:
    * TransformedNamesComparison`) do not satisfy - hence the cast through `Nothing` (the codec's implementation is a
    * single erased object).
    */
  protected def extractObjectSingletonOf[M: Type]: Option[M] =
    Type.ModuleCodec[Nothing].asInstanceOf[TypeCodec[M]].fromType(Type[M]).map(_.value)

  /** `Option`-returning implicit summoning. */
  protected def summonImplicitOptionOf[A: Type]: Option[Expr[A]] = Expr.summonImplicit[A].toOption

  /** Implicit summoning that fails the expansion when nothing is found. */
  protected def summonImplicitUnsafeOf[A: Type]: Expr[A] = Expr.summonImplicit[A].get

  /** Attaches `@nowarn`/`@nowarn(msg)` to the generated expr (the `-Xmacro-settings:chimney.nowarn=...` user feature,
    * used by `GatewayCommons.suppressWarnings`).
    *
    * Hearth's built-in unused-suppression (`Expr.suppressUnused`) covers unused-value warnings; these user-configurable
    * `@nowarn`/`@SuppressWarnings` wrappers are attached cross-platform via `Expr.annotated` (hearth#334), which binds
    * the expr to a fresh `@annotation val`.
    */
  protected def nowarnExpr[A: Type](warnings: Option[String])(expr: Expr[A]): Expr[A] = {
    implicit val nowarnType: Type[scala.annotation.nowarn] = Type.of[scala.annotation.nowarn]
    warnings match {
      case Some(msg) => expr.annotated[scala.annotation.nowarn](Expr(msg).asUntyped)
      case None      => expr.annotated[scala.annotation.nowarn]()
    }
  }

  /** Attaches `@SuppressWarnings(Array(...))` to the generated expr (on by default for linters like WartRemover,
    * configurable with `-Xmacro-settings:chimney.SuppressWarnings=...`) - see [[nowarnExpr]].
    */
  protected def suppressWarningsExpr[A: Type](warnings: List[String])(expr: Expr[A]): Expr[A] = {
    implicit val suppressWarningsType: Type[java.lang.SuppressWarnings] = Type.of[java.lang.SuppressWarnings]
    implicit val stringType: Type[String] = Type.of[String] // for ExprCodec[Array[String]]
    expr.annotated[java.lang.SuppressWarnings](Expr(warnings.toArray).asUntyped)
  }

  /** On Scala 2 `Type.of[F[A, ?]]` in a method with type parameters either loses the wildcard (when `F` is an alias,
    * e.g. `scala.Either`) or produces a type tag that can only be read when scala-reflect is on the classpath of the
    * code calling Chimney's macros - which users don't have. `Type.of[F[Any, ?]]` in a member without type parameters
    * has neither problem, so `ChimneyType.*.inferred` captures such an example once and then replaces the leading type
    * arguments with the actual ones.
    *
    * On Scala 2 the result of a plain re-application would leave the example's existentially-quantified symbols
    * unbound, so [[PlatformBridge]] (Scala 2) overrides it with a version that re-quantifies them.
    */
  protected def reapplyLeadingTypeArgsCompat(wildcardExample: UntypedType, leading: List[UntypedType]): UntypedType = {
    val dealiased = UntypedType.dealias(wildcardExample)
    val existingArgs = UntypedType.typeArguments(dealiased)
    UntypedType.applyTypeArgs(dealiased, leading ++ existingArgs.drop(leading.size))
  }

  // NOTE: there are deliberately NO ambient implicit `Type`s (Int/String/Option/...) - inside `Expr.quote` the
  // cross-quotes plugin summons `Type`s automatically; plain (non-quoted) shared code creates local `implicit val`s
  // with inline `Type.of[...]` (or a helper def with its own `[X: Type]` parameters when existential-imported types
  // are involved).
}
