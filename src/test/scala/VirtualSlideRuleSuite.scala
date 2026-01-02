class VirtualSlideRuleSuite extends munit.FunSuite {
  val rule = new VirtualSlideRule()
  val delta = 0.0001

  test("multiply two positive numbers") {
    val result = rule.multiply(BigDecimal(2.0), BigDecimal(3.0))
    assert(Math.abs(result.doubleValue - 6.0) < delta)
  }

  test("multiply large numbers") {
    val result = rule.multiply(BigDecimal(100.0), BigDecimal(200.0))
    assert(Math.abs(result.doubleValue - 20000.0) < delta)
  }

  test("divide two positive numbers") {
    val result = rule.divide(BigDecimal(6.0), BigDecimal(3.0))
    assert(Math.abs(result.doubleValue - 2.0) < delta)
  }

  test("divide results in fraction") {
    val result = rule.divide(BigDecimal(1.0), BigDecimal(2.0))
    assert(Math.abs(result.doubleValue - 0.5) < delta)
  }

  test("square a number") {
    val result = rule.square(BigDecimal(4.0))
    assert(Math.abs(result.doubleValue - 16.0) < delta)
  }

  test("square root of a perfect square") {
    val result = rule.squareRoot(BigDecimal(16.0))
    assert(Math.abs(result.doubleValue - 4.0) < delta)
  }

  test("square root of a non-perfect square") {
    val result = rule.squareRoot(BigDecimal(2.0))
    assert(Math.abs(result.doubleValue - Math.sqrt(2.0)) < delta)
  }

  test("multiply throws exception for zero") {
    intercept[IllegalArgumentException] {
      rule.multiply(BigDecimal(0.0), BigDecimal(5.0))
    }
  }

  test("multiply throws exception for negative numbers") {
    intercept[IllegalArgumentException] {
      rule.multiply(BigDecimal(-2.0), BigDecimal(5.0))
    }
  }

  test("divide throws exception for zero divisor") {
    intercept[IllegalArgumentException] {
      rule.divide(BigDecimal(5.0), BigDecimal(0.0))
    }
  }

  test("square root throws exception for negative number") {
    intercept[IllegalArgumentException] {
      rule.squareRoot(BigDecimal(-4.0))
    }
  }
}
