package io.scalaland.chimney.internal.runtime

import io.scalaland.chimney.{partial, PartialTransformer, Transformer}

/** Lets the macros generate a derived instance as a lambda on Scala 2.13.
  *
  * Scala 2.13 compiles a lambda typed as a trait to an `invokedynamic` only if the trait has no concrete members, and
  * `Transformer`/`PartialTransformer` have them (`map`, `contramap`, ...), so a lambda typed as one of them is still an
  * anonymous class per derived instance. Typed as one of the member-less traits below, the lambda adds no class file,
  * and a single class shared by every instance turns it into a `Transformer`/`PartialTransformer`.
  */
object LambdaInstances {

  trait TransformerLambda[From, To] {
    def transform(src: From): To
  }

  trait PartialTransformerLambda[From, To] {
    def transform(src: From, failFast: Boolean): partial.Result[To]
  }

  def transformer[From, To](lambda: TransformerLambda[From, To]): Transformer[From, To] =
    new LambdaTransformer(lambda)

  def partialTransformer[From, To](lambda: PartialTransformerLambda[From, To]): PartialTransformer[From, To] =
    new LambdaPartialTransformer(lambda)

  final private class LambdaTransformer[From, To](lambda: TransformerLambda[From, To]) extends Transformer[From, To] {
    def transform(src: From): To = lambda.transform(src)
  }

  final private class LambdaPartialTransformer[From, To](lambda: PartialTransformerLambda[From, To])
      extends PartialTransformer[From, To] {
    def transform(src: From, failFast: Boolean): partial.Result[To] = lambda.transform(src, failFast)
  }
}
