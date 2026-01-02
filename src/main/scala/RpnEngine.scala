import scala.util.{Try, Success, Failure}

// --- Data Types ---

enum RpnValue {
  case Number(value: BigDecimal)
  case VList(elements: List[RpnValue])
  case VMap(elements: Map[String, RpnValue]) // String keys for simplicity
  case VTuple(elements: List[RpnValue]) // Ordered tuple
  case Block(tokens: List[String]) // Code block for HOFs
  case Mark // Internal marker for list construction
  
  // Helpers to safely extract BigDecimal
  def asBigDecimal: Option[BigDecimal] = this match {
    case Number(v) => Some(v)
    case _ => None
  }
}

import RpnValue._

// --- State ---

case class RpnState(stack: List[RpnValue] = List.empty) {
  def push(value: RpnValue): RpnState = copy(stack = value :: stack)
  def pop: (Option[RpnValue], RpnState) = stack match {
    case head :: tail => (Some(head), copy(stack = tail))
    case Nil => (None, this)
  }
}

// --- Engine ---

class RpnEngine(slideRule: VirtualSlideRule) {

  def evaluate(expression: String, initialState: RpnState = RpnState()): Either[String, RpnState] = {
    // Basic tokenizer that handles { ... } blocks
    val tokens = tokenize(expression)
    evaluateTokens(tokens, initialState)
  }

  // A recursive evaluator that can be used by blocks
  def evaluateTokens(tokens: Seq[String], initialState: RpnState): Either[String, RpnState] = {
    tokens.foldLeft[Either[String, RpnState]](Right(initialState)) { (currentStateOrError, token) =>
      currentStateOrError.flatMap(state => processToken(token, state))
    }
  }

  private def tokenize(expr: String): List[String] = {
    // Clean string and split, but respect braces
    // This is a simplified parser. For full robustness, a parser combinator is better.
    // For now, we assume space-separated tokens, but we treat { ... } as a single token 
    // or we handle { and } during processing?
    // Handling { and } during processing is standard RPN (PostScript).
    // { starts a block deferred mode? No, simplified:
    // We will scan for { and } and group them.
    
    val rawTokens = expr.replace("(", " ( ").replace(")", " ) ").replace("[", " [ ").replace("]", " ] ").split("\\s+").filter(_.nonEmpty).toList
    
    // We need a recursive grouper for code blocks
    def groupBlocks(tokens: List[String], depth: Int = 0): (List[String], List[String]) = {
      tokens match {
        case Nil => (Nil, Nil)
        case "{" :: rest =>
          // Start of block
          val (blockContent, remaining) = groupBlocks(rest, depth + 1)
          val blockString = "{" + blockContent.mkString(" ") + "}"
          val (nextGroup, finalRest) = groupBlocks(remaining, depth)
          (blockString :: nextGroup, finalRest)
        case "}" :: rest =>
          if (depth > 0) (Nil, rest) // End of this block
          else { // Unmatched closing brace, treat as token or error? Treat as token for now.
             val (next, finalRest) = groupBlocks(rest, depth)
             ("}" :: next, finalRest)
          }
        case other :: rest =>
          val (next, finalRest) = groupBlocks(rest, depth)
          (other :: next, finalRest)
      }
    }
    
    // Just split for now. We will handle Block construction inside processToken or improved tokenizer later if needed.
    // Actually, "map" needs a Block value. So we MUST produce Block values.
    // Let's implement `{` as "begin collecting tokens" and `}` as "finish collecting".
    // This requires a "compile mode" state. 
    // Since `RpnState` is just stack, we might need a richer Context.
    
    // ALTERNATIVE: Use the tokenizer to pre-group blocks.
    // Simple recursive grouper:
    def parse(ts: List[String]): List[String] = ts match {
      case Nil => Nil
      case "{" :: rest =>
        val (block, after) = extractBlock(rest, 1)
        // Store block as a special token string "{ code }"
        ("{ " + block.mkString(" ") + " }") :: parse(after)
      case t :: rest => t :: parse(rest)
    }

    def extractBlock(ts: List[String], depth: Int): (List[String], List[String]) = ts match {
      case Nil => (Nil, Nil) // Error really
      case "{" :: rest => 
        val (inner, after) = extractBlock(rest, depth + 1)
        ("{ " :: inner) -> after // Reconstruct braces? No, flat list inside.
        // Actually, we want to flatten inner blocks for the token string?
        // Let's keep it simple: consume until matching }.
        val (remBlock, remAfter) = extractBlock(after, depth)
        ("{ " :: inner ::: remBlock, remAfter) // This logic is getting messy.
        
      // Simpler: Just count braces.
      case "}" :: rest =>
        if (depth == 1) (Nil, rest)
        else {
          val (b, a) = extractBlock(rest, depth - 1)
          ("} " :: b, a)
        }
      case t :: rest =>
        val (b, a) = extractBlock(rest, depth)
        (t :: b, a)
    }

    // Correct implementation of extractBlock with simple counting
    def scanBlock(ts: List[String], level: Int, acc: List[String]): (List[String], List[String]) = ts match {
      case Nil => (acc, Nil)
      case "{" :: rest => scanBlock(rest, level + 1, acc :+ "{")
      case "}" :: rest => 
        if (level == 1) (acc, rest)
        else scanBlock(rest, level - 1, acc :+ "}")
      case t :: rest => scanBlock(rest, level, acc :+ t)
    }

    def robustParse(ts: List[String]): List[String] = ts match {
      case Nil => Nil
      case "{" :: rest =>
        val (blockTokens, remaining) = scanBlock(rest, 1, List.empty)
        // We encode the block tokens into a single String token that starts with {
        // We join with space. This assumes tokens don't contain spaces.
        ("{ " + blockTokens.mkString(" ") + " }") :: robustParse(remaining)
      case t :: rest => t :: robustParse(rest)
    }

    robustParse(rawTokens)
  }

  private def processToken(token: String, state: RpnState): Either[String, RpnState] = {
    if (token.startsWith("{") && token.endsWith("}")) {
      // It's a block!
      val innerContent = token.substring(1, token.length - 1).trim
      val blockTokens = if (innerContent.isEmpty) List.empty else tokenize(innerContent) 
      // Note: Recursive tokenize might double-wrap? No, inner string is just text.
      return Right(state.push(Block(blockTokens)))
    }

    token match {
      // --- Arithmetic ---
      case "+" => binaryNumOp(state, (a, b) => a + b)
      case "-" => binaryNumOp(state, (a, b) => a - b)
      case "*" => binaryNumOp(state, (a, b) => slideRule.multiply(a, b))
      case "/" => binaryNumOp(state, (a, b) => slideRule.divide(a, b))
      case "sq" | "sqr" => unaryNumOp(state, x => slideRule.square(x))
      case "sqrt" => unaryNumOp(state, x => slideRule.squareRoot(x))
      case "sin" => unaryNumOp(state, x => BigDecimal(Math.sin(Math.toRadians(x.doubleValue))))
      case "cos" => unaryNumOp(state, x => BigDecimal(Math.cos(Math.toRadians(x.doubleValue))))
      case "tan" => unaryNumOp(state, x => BigDecimal(Math.tan(Math.toRadians(x.doubleValue))))
      case "inv" => unaryNumOp(state, x => if (x == 0) throw new ArithmeticException("Division by zero") else BigDecimal(1.0) / x)
      
      // --- Stack Ops ---
      case "swap" => 
        state.stack match {
          case top :: below :: rest => Right(state.copy(stack = below :: top :: rest))
          case _ => Left("Insufficient operands for swap")
        }
      case "drop" =>
        state.stack match {
          case _ :: rest => Right(state.copy(stack = rest))
          case Nil => Left("Cannot drop from empty stack")
        }
      case "clear" => Right(state.copy(stack = List.empty))

      // --- List / Map Creation ---
      case "[" => Right(state.push(Mark))
      case "]" => createList(state)
      case "mkMap" => createMap(state) // Expects [ key val key val ] mkMap ?? Or just a list on stack?
      // Let's say it takes a VList from stack and converts to Map
      case "mkTuple" => createTuple(state) // Takes top list and makes tuple? Or n items?
      // Let's implement "2 mkTuple" -> makes tuple of top 2 items? 
      // Or "tuple" -> takes a list. "[ 1 2 ] tuple" -> (1, 2)
      case "tuple" => 
         state.stack match {
           case VList(l) :: rest => Right(state.copy(stack = VTuple(l) :: rest))
           case _ => Left("tuple requires a List")
         }
      
      // --- HOFs ---
      case "map" => executeMap(state)
      case "filter" => executeFilter(state)
      case "reduce" => executeReduce(state)
      case "flatMap" => executeFlatMap(state)

      // --- Map Ops ---
      case "keys" => 
        state.stack match {
          case VMap(m) :: rest => 
             // Keys in VMap are String. RPN map keys are String.
             // We should probably allow general keys, but user prompt "Map[K, V]" implies generic.
             // Our VMap implementation currently uses String keys.
             // Let's convert them to Block or String?
             // Since we parse input strings, maybe we should treat keys as simple strings?
             // Let's just return VList of Blocks (tokens) or create a specific String value?
             // We don't have a String Value!
             // Let's add StringValue or reuse Block?
             // Reusing Block for strings is common in some Forths.
             // Let's assume keys are strings that can be parsed as Numbers?
             // For now, keys -> List of Blocks (each containing the key string)
             Right(state.copy(stack = VList(m.keys.map(k => Block(List(k))).toList) :: rest))
          case _ => Left("keys requires a Map")
        }
      case "values" =>
         state.stack match {
           case VMap(m) :: rest => Right(state.copy(stack = VList(m.values.toList) :: rest))
           case _ => Left("values requires a Map")
         }
      case "get" =>
         state.stack match {
           case Block(kTokens) :: VMap(m) :: rest =>
             val key = kTokens.mkString(" ") // Simple key
             m.get(key) match {
               case Some(v) => Right(state.copy(stack = v :: rest))
               case None => Left(s"Key not found: $key") // Or push None?
             }
           case _ => Left("get requires Map and Key(Block)")
         }

      // --- Number Parsing ---
      case number => 
        Try(BigDecimal(number)) match {
          case Success(bd) => Right(state.push(Number(bd)))
          case Failure(_) => 
             // If not a number, maybe it is a string key for a map?
             // Treated as a Block with 1 token?
             // This allows "foo" to be pushed as Block("foo")
             Right(state.push(Block(List(token))))
        }
    }
  }

  // --- Helpers ---

  private def binaryNumOp(state: RpnState, op: (BigDecimal, BigDecimal) => BigDecimal): Either[String, RpnState] = {
    state.stack match {
      case Number(b) :: Number(a) :: rest => 
        Try(op(a, b)) match {
          case Success(result) => Right(state.copy(stack = Number(result) :: rest))
          case Failure(e) => Left(e.getMessage)
        }
      case _ => Left("Binary operation requires two Numbers")
    }
  }

  private def unaryNumOp(state: RpnState, op: BigDecimal => BigDecimal): Either[String, RpnState] = {
    state.stack match {
      case Number(a) :: rest => 
        Try(op(a)) match {
          case Success(result) => Right(state.copy(stack = Number(result) :: rest))
          case Failure(e) => Left(e.getMessage)
        }
      case _ => Left("Unary operation requires a Number")
    }
  }

  private def createList(state: RpnState): Either[String, RpnState] = {
    // Pop until Mark
    def collect(st: List[RpnValue], acc: List[RpnValue]): (List[RpnValue], List[RpnValue]) = st match {
      case Mark :: rest => (acc, rest)
      case h :: rest => collect(rest, h :: acc)
      case Nil => (Nil, Nil) // Error: No mark found
    }
    
    // Check if Mark exists
    if (!state.stack.contains(Mark)) return Left("Stack underflow: No matching '['")

    val (items, rest) = collect(state.stack, Nil)
    // items are in reverse order of popping, which is correct order of pushing (FIFO inside brackets)
    // Wait: [ 1 2 ]. Push 1, Push 2. Stack: 2, 1, Mark.
    // Pop 2, Pop 1. Acc: 2 :: 1 :: Nil.
    // We want List(1, 2).
    // So we need to reverse?
    // collect(2::1::Mark, Nil) -> h=2, acc=2::Nil -> h=1, acc=1::2::Nil.
    // Result List(1, 2). Correct.
    
    Right(state.copy(stack = VList(items) :: rest))
  }

  private def createMap(state: RpnState): Either[String, RpnState] = {
    state.stack match {
      case VList(l) :: rest =>
        // Expect list of even length: key val key val
        if (l.length % 2 != 0) return Left("Map creation requires even number of items in list (key val)")
        
        try {
          val pairs = l.grouped(2).map { 
             case List(Block(k), v) => (k.mkString(" "), v) // Keys must be blocks/strings
             case List(Number(n), v) => (n.toString, v) // Keys can be numbers
             case _ => throw new Exception("Invalid key type")
          }.toMap
          Right(state.copy(stack = VMap(pairs) :: rest))
        } catch {
          case e: Exception => Left(e.getMessage)
        }
      case _ => Left("mkMap requires a List")
    }
  }
  
  private def createTuple(state: RpnState): Either[String, RpnState] = {
    // Takes n items? Or just 2?
    // "tuple" implementation above takes a VList.
    // Let's assume user builds a list then converts.
    Left("Use '[ ... ] tuple' syntax")
  }

  // --- HOF Implementations ---

  private def executeMap(state: RpnState): Either[String, RpnState] = {
    state.stack match {
      case Block(tokens) :: VList(elements) :: rest =>
        // Map: Apply tokens to each element
        // Since operations might fail, we fold with Either
        val mapped = elements.foldLeft[Either[String, List[RpnValue]]](Right(Nil)) { (acc, item) =>
          acc.flatMap { resultList =>
            // Execute block on a stack with just the item? 
            // Or on the main stack?
            // Standard map: item is pushed, block executed.
            // But side effects on `rest` stack?
            // Usually, map is isolated or consumes/produces.
            // Let's assume isolated execution for functional purity or share context?
            // "Scala's map" implies transforming the list.
            // So we execute block with [item].
            val tempState = RpnState(item :: Nil) // Or should we allow access to global context?
            // Accessing global context is dangerous for a pure 'map'. Let's isolate.
            evaluateTokens(tokens, tempState).flatMap {
              resState =>
                resState.stack match {
                  case resItem :: Nil => Right(resultList :+ resItem)
                  case _ => Left("Map block must produce exactly one result per element")
                }
            }
          }
        }
        
        mapped.map(newList => state.copy(stack = VList(newList) :: rest))
        
      case _ => Left("map requires List and Block")
    }
  }

  private def executeFilter(state: RpnState): Either[String, RpnState] = {
    state.stack match {
      case Block(tokens) :: VList(elements) :: rest =>
        val filtered = elements.foldLeft[Either[String, List[RpnValue]]](Right(Nil)) { (acc, item) =>
          acc.flatMap { resultList =>
            val tempState = RpnState(item :: Nil)
            evaluateTokens(tokens, tempState).flatMap {
              resState =>
                resState.stack match {
                  case Number(n) :: Nil => 
                   // Non-zero is true
                   if (n != BigDecimal(0)) Right(resultList :+ item) else Right(resultList)
                  case _ => Left("Filter block must return a Number (boolean)")
                }
            }
          }
        }
        filtered.map(newList => state.copy(stack = VList(newList) :: rest))
      case _ => Left("filter requires List and Block")
    }
  }
  
  private def executeReduce(state: RpnState): Either[String, RpnState] = {
    state.stack match {
      case Block(tokens) :: VList(elements) :: rest =>
        if (elements.isEmpty) return Left("Reduce on empty list")
        
        val result = elements.tail.foldLeft[Either[String, RpnValue]](Right(elements.head)) { (acc, item) =>
          acc.flatMap { accumVal =>
            // Stack: acc item
            val tempState = RpnState(item :: accumVal :: Nil) 
            evaluateTokens(tokens, tempState).flatMap {
              resState =>
                resState.stack match {
                  case res :: Nil => Right(res)
                  case _ => Left("Reduce block must produce exactly one result")
                }
            }
          }
        }
        result.map(res => state.copy(stack = res :: rest))
      case _ => Left("reduce requires List and Block")
    }
  }

  private def executeFlatMap(state: RpnState): Either[String, RpnState] = {
     state.stack match {
      case Block(tokens) :: VList(elements) :: rest =>
        val mapped = elements.foldLeft[Either[String, List[RpnValue]]](Right(Nil)) { (acc, item) =>
          acc.flatMap { resultList =>
            val tempState = RpnState(item :: Nil)
            evaluateTokens(tokens, tempState).flatMap {
              resState =>
                resState.stack match {
                  case VList(subList) :: Nil => Right(resultList ++ subList)
                  case _ => Left("FlatMap block must produce a List")
                }
            }
          }
        }
        mapped.map(newList => state.copy(stack = VList(newList) :: rest))
      case _ => Left("flatMap requires List and Block")
    }
  }

}