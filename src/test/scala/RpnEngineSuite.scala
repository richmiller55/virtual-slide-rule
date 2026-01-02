import RpnValue._

class RpnEngineSuite extends munit.FunSuite {
  val rule = new VirtualSlideRule()
  val engine = new RpnEngine(rule)
  val delta = 0.0001

  // Helper to get result from Either and assert success
  def assertStackTop(result: Either[String, RpnState], expected: Double): Unit = {
    result match {
      case Right(state) =>
        state.stack.headOption match {
          case Some(Number(value)) => assert(Math.abs(value.doubleValue - expected) < delta, s"Expected $expected but got $value")
          case Some(other) => fail(s"Expected Number but got $other")
          case None => fail("Stack is empty")
        }
      case Left(err) => fail(s"Operation failed with error: $err")
    }
  }

  def assertError(result: Either[String, RpnState], expectedErrorFragment: String): Unit = {
    result match {
      case Left(err) => assert(err.contains(expectedErrorFragment), s"Error '$err' did not contain '$expectedErrorFragment'")
      case Right(_) => fail("Expected failure but operation succeeded")
    }
  }

  test("push numbers") {
    val result = engine.evaluate("10 20.5")
    result match {
      case Right(state) => 
        assertEquals(state.stack.length, 2)
        assertEquals(state.stack.head, Number(BigDecimal(20.5)))
        assertEquals(state.stack.tail.head, Number(BigDecimal(10)))
      case Left(err) => fail(err)
    }
  }

  test("addition (native)") {
    assertStackTop(engine.evaluate("3 4 +"), 7.0)
  }

  test("multiplication (via VSR)") {
    assertStackTop(engine.evaluate("2 3 *"), 6.0)
  }

  test("list creation") {
    val result = engine.evaluate("[ 1 2 3 ]")
    result match {
      case Right(state) =>
        state.stack.head match {
          case VList(l) => 
            assertEquals(l.length, 3)
            assertEquals(l.head, Number(BigDecimal(1)))
          case _ => fail("Expected VList")
        }
      case Left(err) => fail(err)
    }
  }

  test("map (HOF) operation") {
    // Square each element: [ 1 2 3 ] { 2 * } map -> [ 2 4 6 ] (Wait 2 * is double. Let's use sq)
    // [ 1 2 3 ] { sq } map -> [ 1 4 9 ]
    val result = engine.evaluate("[ 1 2 3 ] { sq } map")
    result match {
      case Right(state) =>
        state.stack.head match {
          case VList(l) =>
            assertEquals(l(0), Number(BigDecimal(1)))
            assertEquals(l(1), Number(BigDecimal(4)))
            assertEquals(l(2), Number(BigDecimal(9)))
          case _ => fail("Expected VList result")
        }
      case Left(err) => fail(err)
    }
  }

  test("filter (HOF) operation") {
    // Filter > 2. Need boolean logic. 
    // We don't have > operator yet. Let's implement basic boolean logic?
    // Or cheat: filter non-zero.
    // [ 0 1 0 2 ] { } filter? No, block must return boolean (Number).
    // Let's rely on the fact that we can just pass numbers.
    // Let's filter things that square to > 5? Hard without comparison ops.
    // Let's add a "gt" operator or just test with what we have.
    // Let's test with: [ 1 0 2 ] { } filter. Block returns the item itself? 
    // If item is 0, false. If item is != 0, true.
    // So { } (identity) should filter zeros.
    // But `filter` executes block on item. If block is empty, stack has item. 
    // So identity filter works.
    
    val result = engine.evaluate("[ 1 0 2 ] { } filter")
    result match {
      case Right(state) =>
        state.stack.head match {
          case VList(l) =>
            assertEquals(l.length, 2)
            assertEquals(l(0), Number(BigDecimal(1)))
            assertEquals(l(1), Number(BigDecimal(2)))
          case _ => fail("Expected VList")
        }
      case Left(err) => fail(err)
    }
  }

  test("reduce (HOF) operation") {
    // Sum: [ 1 2 3 4 ] { + } reduce -> 10
    assertStackTop(engine.evaluate("[ 1 2 3 4 ] { + } reduce"), 10.0)
  }
  
  test("flatMap (HOF) operation") {
    // [ 1 2 ] { drop [ 0 ] } flatMap -> [ 0 0 ]
    // item is popped by 'drop' so stack is clean before [ 0 ] is pushed.
    
    val result = engine.evaluate("[ 1 2 ] { drop [ 0 ] } flatMap")
    result match {
      case Right(state) =>
         state.stack.head match {
           case VList(l) => 
             assertEquals(l.length, 2) // [0, 0]
             assertEquals(l.head, Number(BigDecimal(0)))
           case _ => fail("Expected VList")
         }
      case Left(err) => fail(err)
    }
  }

  test("map creation and access") {
    // [ "a" 1 "b" 2 ] mkMap
    // { a } get
    val result = engine.evaluate("[ a 1 b 2 ] mkMap { a } get")
    assertStackTop(result, 1.0)
  }

  test("map keys") {
    val result = engine.evaluate("[ a 1 ] mkMap keys")
    result match {
      case Right(state) =>
        state.stack.head match {
          case VList(l) =>
             assertEquals(l.length, 1)
             // Keys are Blocks ("a")
             l.head match {
               case Block(toks) => assertEquals(toks.head, "a")
               case _ => fail("Expected Block key")
             }
          case _ => fail("Expected VList")
        }
      case Left(err) => fail(err)
    }
  }

  test("tuple creation") {
    // [ 1 2 ] tuple
    val result = engine.evaluate("[ 1 2 ] tuple")
    result match {
      case Right(state) =>
        state.stack.head match {
          case VTuple(l) =>
            assertEquals(l.length, 2)
            assertEquals(l.head, Number(BigDecimal(1)))
          case _ => fail("Expected VTuple")
        }
      case Left(err) => fail(err)
    }
  }
}