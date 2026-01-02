class ScaleLogicSuite extends munit.FunSuite {
  val delta = 0.0001

  // Define standard scales for testing
  val linearScale = Scale("L", BigDecimal(0), BigDecimal(10), ScaleTransformation.Linear)
  val logScale = Scale("C", BigDecimal(1), BigDecimal(10), ScaleTransformation.Logarithmic)
  // A scale is 1 to 100
  val squareScale = Scale("A", BigDecimal(1), BigDecimal(100), ScaleTransformation.Quadratic) 

  test("Linear Scale: Value to Position") {
    // 5 is halfway between 0 and 10
    val pos = ScaleLogic.valueToPosition(BigDecimal(5), linearScale)
    assertEqualsDouble(pos, 0.5, delta)
    
    // 0 should be 0.0
    assertEqualsDouble(ScaleLogic.valueToPosition(BigDecimal(0), linearScale), 0.0, delta)

    // 10 should be 1.0
    assertEqualsDouble(ScaleLogic.valueToPosition(BigDecimal(10), linearScale), 1.0, delta)
  }

  test("Linear Scale: Position to Value") {
    val valAt05 = ScaleLogic.positionToValue(0.5, linearScale)
    assert(Math.abs((valAt05 - 5.0).doubleValue) < delta)
  }

  test("Log Scale: Value to Position") {
    // On a log scale (1 to 10), the midpoint (0.5) is sqrt(10) ≈ 3.162
    val midVal = Math.sqrt(10.0)
    val pos = ScaleLogic.valueToPosition(BigDecimal(midVal), logScale)
    assertEqualsDouble(pos, 0.5, delta)

    // log(1) is 0.0 position
    assertEqualsDouble(ScaleLogic.valueToPosition(BigDecimal(1), logScale), 0.0, delta)

    // log(10) is 1.0 position
    assertEqualsDouble(ScaleLogic.valueToPosition(BigDecimal(10), logScale), 1.0, delta)
  }

  test("Log Scale: Position to Value") {
    // Position 0.5 should be sqrt(10)
    val valAt05 = ScaleLogic.positionToValue(0.5, logScale)
    assert(Math.abs((valAt05 - Math.sqrt(10)).doubleValue) < delta)
  }

  test("Quadratic Scale (A Scale): Value to Position") {
    // A scale runs 1 to 100.
    // Midpoint (0.5 position) is 10.
    val pos = ScaleLogic.valueToPosition(BigDecimal(10), squareScale)
    assertEqualsDouble(pos, 0.5, delta)
  }
  
  test("Quadratic Scale: Position to Value") {
      val valAt05 = ScaleLogic.positionToValue(0.5, squareScale)
      assert(Math.abs((valAt05 - 10.0).doubleValue) < delta)
  }

  test("Linear Extrapolation") {
    // 15 on a 0-10 scale should be at 1.5
    val pos = ScaleLogic.valueToPosition(BigDecimal(15), linearScale)
    assertEqualsDouble(pos, 1.5, delta)
  }

  test("Log Negative Value Error") {
    intercept[IllegalArgumentException] {
      ScaleLogic.valueToPosition(BigDecimal(-5), logScale)
    }
  }

  test("Sine Scale: Mapping") {
    val sScale = Scale("S", BigDecimal(5.7), BigDecimal(90), ScaleTransformation.Sine)
    // 90 degrees should be at position 1.0 (sin(90)=1, log(1)=0)
    assertEqualsDouble(ScaleLogic.valueToPosition(BigDecimal(90), sScale), 1.0, delta)
    // Test round trip
    val midVal = ScaleLogic.positionToValue(0.5, sScale)
    val midPos = ScaleLogic.valueToPosition(midVal, sScale)
    assertEqualsDouble(midPos, 0.5, delta)
  }

  test("Inverse Scale: Mapping") {
    val ciScale = Scale("CI", BigDecimal(1), BigDecimal(10), ScaleTransformation.Inverse)
    // 1 should be at position 0.0
    assertEqualsDouble(ScaleLogic.valueToPosition(BigDecimal(1), ciScale), 0.0, delta)
    // 10 should be at position 1.0
    assertEqualsDouble(ScaleLogic.valueToPosition(BigDecimal(10), ciScale), 1.0, delta)
    // Note: In log(1/x), 1 is log(1)=0, 10 is log(0.1)=-1. 
    // Range is log(0.1) - log(1) = -1.
    // 2 is log(0.5) = -0.3. Pos = -0.3 / -1 = 0.3
    // 5 is log(0.2) = -0.6. Pos = -0.6 / -1 = 0.6
    val pos2 = ScaleLogic.valueToPosition(BigDecimal(2), ciScale)
    val pos5 = ScaleLogic.valueToPosition(BigDecimal(5), ciScale)
    assert(pos2 < pos5) 
  }
}
