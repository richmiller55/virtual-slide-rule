package vsr.padic

class PAdicNumberSuite extends munit.FunSuite {

  test("Construction from Integer") {
    // 10 in base 2: 10 = 1*2^1 + 0*2^2 + 1*2^3 = ...01010_2
    // My implementation: 10 = 2^1 * (1 + 0*2 + 1*4) => valuation 1, digits [1, 0, 1]
    // 10 / 2 = 5. 5 in base 2 is 101 (1 + 0*2 + 1*4).
    val n = PAdicNumber.fromInt(10, 2)
    assertEquals(n.valuation, 1)
    assertEquals(n.digits.take(3), List(1, 0, 1))
  }

  test("Addition (Simple)") {
    // 2 + 2 = 4
    val two = PAdicNumber.fromInt(2, 5)
    val sum = two + two
    val four = PAdicNumber.fromInt(4, 5)
    // 4 in base 5 is just digit 4, valuation 0.
    assertEquals(sum.toString, four.toString)
  }

  test("Addition (Carry)") {
    // 3 + 4 in base 5. 3+4=7 = 2 + 1*5. 12_5.
    val three = PAdicNumber.fromInt(3, 5)
    val four = PAdicNumber.fromInt(4, 5)
    val sum = three + four
    // Expected: 7. Valuation 0. Digits [2, 1] (2 + 1*5)
    assertEquals(sum.digits.take(2), List(2, 1))
    assertEquals(sum.valuation, 0)
  }
  
  test("Addition (Different Valuations)") {
    // 5 + 1 in base 5.
    // 5 = 1*5^1 (val 1, digit 1)
    // 1 = 1*5^0 (val 0, digit 1)
    // Sum = 1 + 1*5. Digits [1, 1], val 0.
    val five = PAdicNumber.fromInt(5, 5)
    val one = PAdicNumber.fromInt(1, 5)
    val sum = five + one
    assertEquals(sum.valuation, 0)
    assertEquals(sum.digits.take(2), List(1, 1))
  }

  test("Subtraction (Negative Result)") {
    // 1 - 2 in base 5. -1.
    // -1 in 5-adic: 4 + 4*5 + 4*5^2 ...
    val one = PAdicNumber.fromInt(1, 5)
    val two = PAdicNumber.fromInt(2, 5)
    val res = one - two
    assertEquals(res.digits.take(5), List(4, 4, 4, 4, 4))
  }
  
  test("Multiplication") {
    // 5 * 5 = 25 in base 5.
    // 5 = 1*5^1.
    // 25 = 1*5^2.
    val five = PAdicNumber.fromInt(5, 5)
    val res = five * five
    assertEquals(res.valuation, 2)
    assertEquals(res.digits.head, 1)
  }
  
  test("Division (Inverse)") {
    // 1 / 3 in base 5.
    // 3 * x = 1.
    // 3 * 2 = 6 = 1 + 5.
    // x starts with 2.
    // ...
    val one = PAdicNumber.fromInt(1, 5)
    val three = PAdicNumber.fromInt(3, 5)
    val third = one / three
    
    // Check property: third * 3 = 1
    val check = third * three
    // Should be 1 + 0*5 + ...
    assertEquals(check.digits.head, 1)
    assertEquals(check.digits.tail.take(5).forall(_ == 0), true)
  }

  test("Visualizer String") {
     val n = PAdicNumber.fromInt(10, 5) // 2 * 5^1
     // "2*5" or similar
     assert(n.prettyString.contains("2*5"))
  }
}
