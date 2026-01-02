enum ScaleTransformation {
  case Linear
  case Logarithmic      // Standard C/D scales
  case Quadratic        // A/B scales (squares)
  case Cubic            // K scale (cubes)
  case Sine             // S scale: log(sin(theta))
  case Tangent          // T scale: log(tan(theta))
  case Inverse          // CI/DI scales: log(1/x)
}

case class Scale(
  name: String, // e.g., "D", "C", "A", "K"
  min: BigDecimal,
  max: BigDecimal,
  transformation: ScaleTransformation,
  // Other properties like inversion points, special markings, etc.
)

case class CursorPosition(
  scaleName: String,
  value: BigDecimal,
  pixelPosition: Double // Position along the scale for rendering
)

case class SlidePosition(
  offsetValue: BigDecimal // The value on the main scale (e.g., D) that aligns with the '1' or '10' of the C scale.
)

case class VirtualSlideRuleState(
  // The definition of all available scales
  scales: Seq[Scale], 
  
  // The current position of the slide (the central moving part)
  slidePosition: SlidePosition, 
  
  // The current position(s) of the cursor/hairline (the transparent runner)
  cursorPositions: Seq[CursorPosition], 
  
  // The currently active scales being used for a calculation (e.g., C and D)
  activeCalculationScales: (String, String) 
)

// A simple implementation of a virtual slide rule in Scala
// The core principle of a slide rule is that multiplication (A * B) is performed by
// adding the logarithms of the numbers (log(A) + log(B)), and division (A / B) is
// performed by subtracting the logarithms (log(A) - log(B)).

class VirtualSlideRule {

  /**
   * Performs multiplication by adding the logarithms of the two numbers and then
   * taking the anti-logarithm (exponentiating the sum).
   * @param a The first number (multiplicand).
   * @param b The second number (multiplier).
   * @return The product of a and b.
   */
  def multiply(a: BigDecimal, b: BigDecimal): BigDecimal = {
    // Handle non-positive inputs which are outside the scope of a basic log-based slide rule
    if (a <= 0 || b <= 0) {
      throw new IllegalArgumentException("Slide rules traditionally operate on positive numbers. Input must be greater than 0.")
    }

    try {
      // 1. Take the logarithm of each number (simulating reading the C or D scale)
      val logA = Math.log(a.doubleValue)
      val logB = Math.log(b.doubleValue)

      // 2. Add the logarithms (simulating sliding the rule)
      val logProduct = logA + logB

      // 3. Take the anti-logarithm (e^x) to get the result (simulating reading the C or D scale again)
      BigDecimal(Math.exp(logProduct))
    } catch {
      case e: Exception =>
        println(s"An error occurred during multiplication: ${e.getMessage}")
        // Return a representation of NaN for BigDecimal if needed, or rethrow. 
        // BigDecimal doesn't have a standard NaN, so we might return 0 or throw.
        // For now, consistent with Double.NaN behavior in spirit, but BigDecimal has no NaN.
        throw e 
    }
  }

  /**
   * Performs division by subtracting the logarithm of the divisor from the logarithm
   * of the dividend, and then taking the anti-logarithm.
   * @param a The dividend.
   * @param b The divisor.
   * @return The quotient of a divided by b.
   */
  def divide(a: BigDecimal, b: BigDecimal): BigDecimal = {
    // Handle non-positive inputs and division by zero
    if (a <= 0 || b <= 0) {
      throw new IllegalArgumentException("Slide rules traditionally operate on positive numbers. Input must be greater than 0.")
    }

    try {
      // 1. Take the logarithm of the numbers
      val logA = Math.log(a.doubleValue)
      val logB = Math.log(b.doubleValue)

      // 2. Subtract the logarithms
      val logQuotient = logA - logB

      // 3. Take the anti-logarithm (e^x) to get the result
      BigDecimal(Math.exp(logQuotient))
    } catch {
      case e: Exception =>
        println(s"An error occurred during division: ${e.getMessage}")
        throw e
    }
  }

  /**
   * Calculates the square of a number, simulating the A or B scale (2x log scale).
   * @param x The number to square.
   * @return The square of x.
   */
  def square(x: BigDecimal): BigDecimal = {
    if (x <= 0) {
       throw new IllegalArgumentException("Input must be greater than 0.")
    }
    x * x // Direct calculation for simplicity, but conceptually: Math.exp(2 * Math.log(x))
  }

  /**
   * Calculates the square root of a number, simulating the A or B scale (1/2 log scale).
   * @param x The number to find the square root of.
   * @return The square root of x.
   */
  def squareRoot(x: BigDecimal): BigDecimal = {
    if (x < 0) {
      throw new IllegalArgumentException("Cannot calculate the square root of a negative number.")
    }
    BigDecimal(Math.sqrt(x.doubleValue)) // Direct calculation, but conceptually: Math.exp(0.5 * Math.log(x))
  }
}

// Example usage
object SlideRuleDemo extends App {
  val rule = new VirtualSlideRule()

  println("--- Virtual Slide Rule Demo ---")

  // Multiplication: 25 * 4 = 100
  try {
    val a = BigDecimal(25.0)
    val b = BigDecimal(4.0)
    val product = rule.multiply(a, b)
    println(s"Multiplication: $a * $b = $product (Expected: 100.0)")
  } catch {
    case e: Exception => println(s"Multiplication Error: ${e.getMessage}")
  }

  // Division: 121 / 11 = 11
  try {
    val c = BigDecimal(121.0)
    val d = BigDecimal(11.0)
    val quotient = rule.divide(c, d)
    println(s"Division: $c / $d = $quotient (Expected: 11.0)")
  } catch {
    case e: Exception => println(s"Division Error: ${e.getMessage}")
  }

  // Square: 9^2 = 81
  try {
    val x = BigDecimal(9.0)
    val squared = rule.square(x)
    println(s"Square: $x^2 = $squared (Expected: 81.0)")
  } catch {
    case e: Exception => println(s"Square Error: ${e.getMessage}")
  }

  // Square Root: sqrt(64) = 8
  try {
    val y = BigDecimal(64.0)
    val root = rule.squareRoot(y)
    println(s"Square Root: sqrt($y) = $root (Expected: 8.0)")
  } catch {
    case e: Exception => println(s"Square Root Error: ${e.getMessage}")
  }

  // Error Case Example
  try {
    rule.multiply(BigDecimal(-5.0), BigDecimal(10.0))
  } catch {
    case e: IllegalArgumentException => println(s"Caught expected error: ${e.getMessage}")
  }
}

