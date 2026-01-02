package vsr.padic

import scala.annotation.tailrec

/**
 * Represents a p-adic number with a specific precision.
 * Format: p^valuation * (d0 + d1*p + d2*p^2 + ... + dn*p^n)
 * where d0 != 0 (unless the number is zero).
 * 
 * @param p The prime base.
 * @param digits The sequence of coefficients [d0, d1, ...].
 * @param valuation The exponent of p for the first digit.
 * @param precision The maximum number of digits stored.
 */
case class PAdicNumber(p: Int, digits: List[Int], valuation: Int, precision: Int = 20) {

  // Normalized zero check
  lazy val isZero: Boolean = digits.isEmpty || digits.forall(_ == 0)

  override def toString: String = {
    if (isZero) "0"
    else {
      // Format: ...a2 a1 a0 . p^valuation
      // This is a common notation: just list digits and indicate the "p-point"
      val coeffs = digits.mkString(" ")
      s"($coeffs) * $p^$valuation (mod $p^${valuation + precision})"
    }
  }
  
  def prettyString: String = {
     if (isZero) "0"
     else {
       // expansion: ... + d2*p^(v+2) + d1*p^(v+1) + d0*p^v
       val terms = digits.zipWithIndex.map { case (d, i) =>
         if (d == 0) "" else {
           val power = valuation + i
           if (power == 0) s"$d"
           else if (power == 1) s"${d}*$p"
           else s"${d}*$p^$power"
         }
       }.filter(_.nonEmpty).reverse
       terms.mkString(" + ")
     }
  }

  def +(other: PAdicNumber): PAdicNumber = {
    checkPrime(other)
    if (this.isZero) return other
    if (other.isZero) return this
    
    val minVal = math.min(this.valuation, other.valuation)
    val alignThis = this.shiftDigits(this.valuation - minVal)
    val alignOther = other.shiftDigits(other.valuation - minVal)
    
    val sumDigits = addLists(alignThis, alignOther, 0, p)
    
    PAdicNumber.normalize(p, sumDigits, minVal, precision)
  }

  def -(other: PAdicNumber): PAdicNumber = {
    this + other.negate
  }

  def *(other: PAdicNumber): PAdicNumber = {
    checkPrime(other)
    if (this.isZero || other.isZero) return PAdicNumber.zero(p, precision)
    
    // Convolve digits
    // (sum a_i p^i) * (sum b_j p^j) = sum c_k p^k
    // c_k = sum (a_i * b_j) where i+j = k
    // New valuation = v1 + v2
    
    // Naive convolution for fixed precision
    val rawProd = Array.fill(precision * 2)(0)
    for { 
      (d1, i) <- digits.zipWithIndex
      (d2, j) <- other.digits.zipWithIndex
      if i + j < precision // optimization
    } { 
      rawProd(i + j) += d1 * d2
    }
    
    // Propagate carries
    val carried = normalizeList(rawProd.toList, p, precision + 5)
    PAdicNumber.normalize(p, carried, this.valuation + other.valuation, precision)
  }
  
  // Computes multiplicative inverse (1/x) using Newton's method or long division
  def inverse: PAdicNumber = {
    if (isZero) throw new ArithmeticException("Cannot invert p-adic zero")
    
    // 1 / (u * p^v) = (1/u) * p^-v
    // We only need to invert the unit part (valuation 0)
    // Algorithm: Long division 1 / digits
    
    val target = 1 :: List.fill(precision)(0) // Represents 1
    val resultDigits = longDivide(target, digits, p, precision)
    
    PAdicNumber.normalize(p, resultDigits, -valuation, precision)
  }
  
  def /(other: PAdicNumber): PAdicNumber = this * other.inverse

  def negate: PAdicNumber = {
    if (isZero) this
    else {
      // -x = (p-1) * x_inverse_digits? No.
      // In p-adics, -1 = (p-1) + (p-1)p + ...
      // Just multiply by -1 and normalize
      val negDigits = digits.map(_ * -1)
      // Normalize handles negative coefficients by borrowing
      PAdicNumber.normalize(p, negDigits, valuation, precision)
    }
  }

  private def checkPrime(other: PAdicNumber): Unit = {
    if (this.p != other.p) throw new IllegalArgumentException(s"Primes must match: ${this.p} vs ${other.p}")
  }

  private def shiftDigits(shift: Int): List[Int] = {
    if (shift == 0) digits
    else List.fill(shift)(0) ++ digits
  }

  private def addLists(l1: List[Int], l2: List[Int], carry: Int, base: Int): List[Int] = {
    if (l1.isEmpty && l2.isEmpty && carry == 0) Nil
    else {
      val h1 = l1.headOption.getOrElse(0)
      val h2 = l2.headOption.getOrElse(0)
      val sum = h1 + h2 + carry
      val digit = sum % base // In Scala % can be negative for negative operands, but inputs here positive?
                             // wait, for subtraction we might rely on negate.
                             // normalizeList handles standard carry logic.
      val newCarry = sum / base
      // This simple logic assumes inputs are positive. 
      // But normalizeList is more robust. Let's use it?
      // No, for addition of two valid p-adic numbers, digits are positive.
      (sum % base) :: addLists(l1.drop(1), l2.drop(1), sum / base, base)
    }
  }

    // Handle carries for an arbitrary list of integers (can be > p or negative)
    private def normalizeList(list: List[Int], base: Int, limit: Int): List[Int] = {
      if (limit <= 0) Nil
      else list match {
        case Nil => Nil
        case head :: tail =>
          // Standardize Euclidean division for negative numbers:
          val rem = head % base
          val (digit, carry) = if (rem < 0) (rem + base, (head / base) - 1) else (rem, head / base)
          
          if (carry == 0) digit :: normalizeList(tail, base, limit - 1)
          else {
             // Propagate carry to next position
             if (tail.isEmpty) digit :: normalizeList(List(carry), base, limit - 1)
             else digit :: normalizeList(tail.head + carry :: tail.tail, base, limit - 1)
          }
      }
    }
    
    // Returns quotient digits
    private def longDivide(numerator: List[Int], denominator: List[Int], base: Int, maxDepth: Int): List[Int] = {
      if (maxDepth <= 0) Nil
      else {
        // Solve: d0 * x = n0 (mod p)
        // x = n0 * inv(d0) (mod p)
        val n0 = numerator.headOption.getOrElse(0)
        val d0 = denominator.headOption.getOrElse(0) // d0 must be non-zero for valid unit
        
        val invD0 = modInverse(d0, base)
        val q = (n0 * invD0) % base
        
        // subtract q * denominator from numerator
        // numerator = numerator - (denominator * q)
        // But we are working digit by digit. 
        // The first digit becomes 0. We shift and recurse.
        
        // Calculate q * denominator
        val subtrahend = normalizeList(denominator.map(_ * q), base, maxDepth + 5)
        
        // Perform subtraction: Num - Sub
        // Since we work with lists, let's just create a list of negative digits and normalize
        val subNeg = subtrahend.map(_ * -1)
        val remainder = normalizeList(addLists(numerator, subNeg, 0, base), base, maxDepth + 5)
        
        // The first digit of remainder should be 0 (by definition of q)
        // So we drop it for the next step (divide by p effectively)
        q :: longDivide(remainder.drop(1), denominator, base, maxDepth - 1)
      }
    }
    
    private def modInverse(n: Int, p: Int): Int = {
       // Brute force for small p
       (1 until p).find(x => (n * x) % p == 1).getOrElse(throw new ArithmeticException(s"No inverse for $n mod $p"))
    }
  }
  
  object PAdicNumber {
    def zero(p: Int, precision: Int = 20): PAdicNumber = PAdicNumber(p, List(), 0, precision)
    
    def fromInt(n: Int, p: Int, precision: Int = 20): PAdicNumber = {
      if (n == 0) zero(p, precision)
      else {
        // find valuation
        val (valN, unitN) = extractValuation(n, p)
        // convert unitN to base p digits
        val digits = toBaseP(unitN, p)
        PAdicNumber(p, digits, valN, precision)
      }
    }
  
    def normalize(p: Int, rawDigits: List[Int], rawValuation: Int, precision: Int): PAdicNumber = {
       // 1. handle carries with limit
       val limit = precision + 5 // buffer for calculations
       val carryFixed = handleCarries(rawDigits, p, limit)
       
       // 2. trim trailing zeros (which are leading in the expansion order if finite, but here high powers)
       // Actually, we want to keep up to 'precision' digits.
       // But strictly, we check for leading zeros at the start (lowest power) to adjust valuation.
       
       val (zeros, significant) = carryFixed.span(_ == 0)
       
       if (significant.isEmpty) zero(p, precision)
       else {
         val newValuation = rawValuation + zeros.length
         val truncated = significant.take(precision)
         PAdicNumber(p, truncated, newValuation, precision)
       }
    }
    
    private def extractValuation(n: Int, p: Int): (Int, Int) = {
      if (n % p != 0) (0, n)
      else {
        val (v, next) = extractValuation(n / p, p)
        (v + 1, next)
      }
    }
    
    private def toBaseP(n: Int, p: Int): List[Int] = {
      if (n == 0) Nil
      else {
         val rem = n % p
         // Handle negative n if input was negative int
         val (digit, nextN) = if (rem < 0) (rem + p, (n / p) - 1) else (rem, n / p)
         digit :: toBaseP(nextN, p)
      }
    }
  
    private def handleCarries(list: List[Int], base: Int, limit: Int): List[Int] = {
      if (limit <= 0) Nil 
      else list match {
        case Nil => Nil
        case head :: tail =>
          val rem = head % base
          val (digit, carry) = if (rem < 0) (rem + base, (head / base) - 1) else (rem, head / base)
          
          if (carry == 0) digit :: handleCarries(tail, base, limit - 1)
          else {
             if (tail.isEmpty) digit :: handleCarries(List(carry), base, limit - 1)
             else digit :: handleCarries(tail.head + carry :: tail.tail, base, limit - 1)
          }
      }
    }
  }
// Helper for "Tree Visualization"
object PAdicVisualizer {
  // Generates a simple text tree of the first k digits
  def visualizeTree(numbers: Seq[PAdicNumber]): String = {
    // This could group numbers by their first digit, then second, etc.
    // For now, let's just return a list string.
    numbers.map(_.prettyString).mkString("\n")
  }
}
