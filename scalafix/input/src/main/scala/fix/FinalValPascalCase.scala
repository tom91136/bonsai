/*
rule = FinalValPascalCase
 */
package fix

object FinalValPascalCase {
  final val lowerCase               = 1      // assert: FinalValPascalCase.final-val-name
  private final val SCREAMING_SNAKE = 2      // assert: FinalValPascalCase.final-val-name
  final val `3D`                    = 3      // assert: FinalValPascalCase.final-val-name
  final val `has space`             = 4      // assert: FinalValPascalCase.final-val-name
  final val First, second           = 5      // assert: FinalValPascalCase.final-val-name
  final val (_, tupleValue)         = (6, 7) // assert: FinalValPascalCase.final-val-name
  final lazy val lazyValue          = 13     // assert: FinalValPascalCase.final-val-name
  final val MaximumBytes            = 8
  final val HTTP2Port               = 9
  final val M0                      = 10
  val ordinaryValue                 = 11 // assert: FinalValPascalCase.final-val-name
  val computedValue                 = math.max(1, 2)
  val empty                         = List.empty[Int]
  final def ordinaryMethod: Int     = ordinaryValue

  @SuppressWarnings(Array("scalafix:FinalValPascalCase"))
  final val external_name = 12
}

trait FinalValInterface {
  def kind: String
  def title: String
}

object FinalValImpl extends FinalValInterface {
  override val kind: String = "dog"
  val title: String         = "dog"
  val helper: String        = "breed" // assert: FinalValPascalCase.final-val-name
}

enum FinalValKind { case Dog, Hen }

object FinalValRegistry {
  val all: List[FinalValKind] = FinalValKind.values.toList.map(identity) // assert: FinalValPascalCase.final-val-name
}

class FinalParameter(final val badName: Int) // assert: FinalValPascalCase.final-val-name
class PascalParameter(final val GoodName: Int)
