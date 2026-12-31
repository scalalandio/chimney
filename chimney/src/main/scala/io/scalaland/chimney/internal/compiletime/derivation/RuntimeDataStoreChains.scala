package io.scalaland.chimney.internal.compiletime.derivation

import io.scalaland.chimney.internal.runtime

/** Reads a DSL chain (`.withFieldConst(...).enableX.withFieldComputed(...)`) at the macro call site, so that the values
  * passed to its modifiers can be put into a fresh `RuntimeDataStore` instead of being prepended one by one at runtime.
  */
private[compiletime] trait RuntimeDataStoreChains { this: hearth.MacroCommons =>

  /** Where the chain starts: [[RuntimeDataChain.EmptyBase]] when no data was added before the analyzed modifiers,
    * [[RuntimeDataChain.OpaqueBase]] when the chain continues a value we cannot see through (e.g. a `val`).
    */
  sealed protected trait RuntimeDataChain {
    def data: List[UntypedExpr]
  }
  protected object RuntimeDataChain {

    /** @param baseConstructorArgs
      *   arguments of the constructor (`new TransformerInto(source, td)`) the chain starts from, if visible
      */
    final case class EmptyBase(data: List[UntypedExpr], baseConstructorArgs: Option[List[UntypedExpr]])
        extends RuntimeDataChain
    final case class OpaqueBase(base: UntypedExpr, data: List[UntypedExpr]) extends RuntimeDataChain
  }

  private lazy val runtimeDataUpdateMethods: List[UntypedMethod] = {
    implicit val WithRuntimeDataStoreModule: Type[runtime.WithRuntimeDataStore.type] =
      Type.of[runtime.WithRuntimeDataStore.type]
    Method.select[runtime.WithRuntimeDataStore.type].named("update").toUntypedList
  }

  private lazy val runtimeDataEmptyMethods: List[UntypedMethod] = {
    implicit val RuntimeDataStoreModule: Type[runtime.RuntimeDataStore.type] = Type.of[runtime.RuntimeDataStore.type]
    Method.select[runtime.RuntimeDataStore.type].named("empty").toUntypedList
  }

  private lazy val emptyOverrides: List[UntypedType] = List(
    Type.of[runtime.TransformerOverrides.Empty].asUntyped,
    Type.of[runtime.PatcherOverrides.Empty].asUntyped
  )

  protected def analyzeRuntimeDataChain(prefix: UntypedExpr): RuntimeDataChain = {
    import DestructuredExpr.MethodCall

    def valueArgs(call: MethodCall): List[DestructuredExpr] =
      call.applied.collect { case values: MethodCall.AppliedValues => values.args }.flatten

    def instance(call: MethodCall): Option[DestructuredExpr] =
      call.applied.collectFirst { case instance: MethodCall.AppliedInstance => instance.value }

    def isCall(node: DestructuredExpr, methods: List[UntypedMethod]): Boolean = node match {
      case call: MethodCall => methods.contains(call.method.asUntyped)
      case _                => false
    }

    def stripCasts(node: DestructuredExpr): DestructuredExpr = node match {
      case call: MethodCall if call.method.name == "asInstanceOf" => instance(call).fold(node)(stripCasts)
      case other                                                  => other
    }

    def hasEmptyOverrides(node: DestructuredExpr): Boolean =
      UntypedType
        .typeArguments(node.tpe.Underlying.asUntyped)
        .exists(arg => emptyOverrides.exists(UntypedType.isSameAs(arg, _)))

    // `new Wrapper(inner).method...` - a flag wrapper or an extension method on the chain built so far
    object WrapperCall {
      def unapply(node: DestructuredExpr): Option[DestructuredExpr] = node match {
        case call: MethodCall if !call.method.isConstructor =>
          instance(call)
            .map(stripCasts)
            .collect {
              case wrapper: MethodCall if wrapper.method.isConstructor =>
                valueArgs(wrapper) match {
                  case List(inner) => Some(inner)
                  case _           => None
                }
            }
            .flatten
        case _ => None
      }
    }

    // `WithRuntimeDataStore.update(inner, data)`
    object Update {
      def unapply(node: DestructuredExpr): Option[(DestructuredExpr, DestructuredExpr)] = node match {
        case call: MethodCall if isCall(call, runtimeDataUpdateMethods) =>
          valueArgs(call) match {
            case List(inner, data) => Some((inner, data))
            case _                 => None
          }
        case _ => None
      }
    }

    def baseConstructorArgs(node: DestructuredExpr): Option[List[UntypedExpr]] = stripCasts(node) match {
      case Update(inner, _)                              => baseConstructorArgs(inner)
      case WrapperCall(inner)                            => baseConstructorArgs(inner)
      case call: MethodCall if call.method.isConstructor => Some(valueArgs(call).map(_.toUntypedExpr))
      case _                                             => None
    }

    val data = List.newBuilder[UntypedExpr]
    def walk(node: DestructuredExpr): Either[Unit, UntypedExpr] = stripCasts(node) match {
      case Update(inner, value) =>
        data += value.toUntypedExpr
        walk(inner)
      case wrapped @ WrapperCall(inner) =>
        if (hasEmptyOverrides(wrapped)) Left(()) else walk(inner)
      case call: MethodCall if call.method.isConstructor =>
        if (valueArgs(call).exists(arg => isCall(stripCasts(arg), runtimeDataEmptyMethods))) Left(())
        else Right(call.toUntypedExpr)
      // the user's own `val`, even without data, stays referenced: skipping it would make it unused
      case reference: DestructuredExpr.LocalReference if !reference.binding.isInlineProxy =>
        Right(reference.toUntypedExpr)
      case core =>
        if (hasEmptyOverrides(core)) Left(()) else Right(core.toUntypedExpr)
    }

    val parsed = DestructuredExpr.parseUntyped(prefix)
    walk(parsed) match {
      case Left(_)     => RuntimeDataChain.EmptyBase(data.result(), baseConstructorArgs(parsed))
      case Right(base) => RuntimeDataChain.OpaqueBase(base, data.result())
    }
  }

  /** The `Overrides` and `Flags` type arguments of a DSL value (`TransformerDefinition`, `TransformerInto`, ...).
    *
    * A chain inlined into the user's own `inline def` reaches the macro as a reference to an inlining proxy, typed with
    * the proxy's path-dependent `TransformerInto_this.Overrides`, or with a wildcard `Overrides` (a flag modifier
    * returns `UpdateFlag[...]` of the type it was called on, whose `Overrides` the proxy widened). The proxy was bound
    * to the chain itself: the `Overrides` are read from the nearest call in it that has them, the `Flags` from the base
    * type of the value.
    */
  protected def resolveOverridesAndFlags(dslValue: UntypedExpr): Option[(??, ??)] = {
    import DestructuredExpr.{Block, LocalReference, MethodCall}

    def isConfiguration(tpe: UntypedType): Boolean =
      UntypedType.isProperType(tpe) && UntypedType.isClass(UntypedType.dealias(tpe))

    def configurationOf(tpe: UntypedType): (Option[UntypedType], Option[UntypedType]) =
      (tpe :: UntypedType.baseClasses(tpe)).iterator
        .map(base => UntypedType.typeArguments(UntypedType.dealias(base)))
        .collectFirst { case _ :: _ :: overrides :: flags :: Nil =>
          (Some(overrides).filter(isConfiguration), Some(flags).filter(isConfiguration))
        }
        .getOrElse((None, None))

    def instance(call: MethodCall): Option[DestructuredExpr] =
      call.applied.collectFirst { case instance: MethodCall.AppliedInstance => instance.value }

    // the same value: through proxies, blocks, and `TransformerInto_this.td` (which shares its configuration)
    def sameValue(node: DestructuredExpr): Option[DestructuredExpr] = node match {
      case reference: LocalReference                             => reference.binding.rhs
      case block: Block                                          => Some(block.result)
      case call: MethodCall if call.method.isConstructorArgument => instance(call)
      case _                                                     => None
    }

    def flagsOf(node: DestructuredExpr): Option[UntypedType] =
      configurationOf(node.tpe.Underlying.asUntyped)._2.orElse(sameValue(node).flatMap(flagsOf))

    // modifiers of flags keep the `Overrides` of the value they were called on
    def overridesOf(node: DestructuredExpr): Option[UntypedType] =
      configurationOf(node.tpe.Underlying.asUntyped)._1.orElse(node match {
        case call: MethodCall if !call.method.isConstructorArgument => instance(call).flatMap(overridesOf)
        case _                                                      => sameValue(node).flatMap(overridesOf)
      })

    val parsed = DestructuredExpr.parseUntyped(dslValue)
    for {
      overrides <- overridesOf(parsed)
      flags <- flagsOf(parsed)
    } yield (UntypedType.as_??(overrides), UntypedType.as_??(flags))
  }
}
