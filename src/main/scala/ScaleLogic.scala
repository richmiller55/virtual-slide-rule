import scala.math.BigDecimal

object ScaleLogic {

  /**
   * Converts a real-world value to a normalized position (typically 0.0 to 1.0)
   * relative to the scale's min and max.
   * 
   * @param value The value to map (e.g., 25.0).
   * @param scale The scale definition containing min, max, and transformation type.
   * @return The normalized position as a Double.
   */
  def valueToPosition(value: BigDecimal, scale: Scale): Double = {
    // Basic validation
    if (value < scale.min || value > scale.max) {
      // In a real UI, we might clamp or return values < 0 or > 1.
      // For now, we allow extrapolation but results might be visually "off-screen".
    }

    scale.transformation match {
      case ScaleTransformation.Linear =>
        val range = scale.max - scale.min
        if (range == 0) 0.0 
        else ((value - scale.min) / range).doubleValue

      case ScaleTransformation.Logarithmic =>
        // P = (log(val) - log(min)) / (log(max) - log(min))
        // Requires positive values
        if (value <= 0 || scale.min <= 0 || scale.max <= 0) {
           throw new IllegalArgumentException("Logarithmic scales require positive values.")
        }
        val logVal = Math.log(value.doubleValue)
        val logMin = Math.log(scale.min.doubleValue)
        val logMax = Math.log(scale.max.doubleValue)
        val range = logMax - logMin
        if (range == 0) 0.0 else (logVal - logMin) / range

      case ScaleTransformation.Quadratic =>
        // A/B scales are log(x^2), handled by setting min/max appropriately on a log scale
        valueToPosition(value, scale.copy(transformation = ScaleTransformation.Logarithmic))

      case ScaleTransformation.Cubic =>
        // K scales are log(x^3)
        valueToPosition(value, scale.copy(transformation = ScaleTransformation.Logarithmic))

      case ScaleTransformation.Sine =>
        // Standard S scale: position is proportional to log(sin(theta))
        // Typically theta is in degrees for slide rules
        val rad = Math.toRadians(value.doubleValue)
        val radMin = Math.toRadians(scale.min.doubleValue)
        val radMax = Math.toRadians(scale.max.doubleValue)
        val logSin = Math.log(Math.sin(rad))
        val logSinMin = Math.log(Math.sin(radMin))
        val logSinMax = Math.log(Math.sin(radMax))
        val range = logSinMax - logSinMin
        if (range == 0) 0.0 else (logSin - logSinMin) / range

      case ScaleTransformation.Tangent =>
        // Standard T scale: position is proportional to log(tan(theta))
        val rad = Math.toRadians(value.doubleValue)
        val radMin = Math.toRadians(scale.min.doubleValue)
        val radMax = Math.toRadians(scale.max.doubleValue)
        val logTan = Math.log(Math.tan(rad))
        val logTanMin = Math.log(Math.tan(radMin))
        val logTanMax = Math.log(Math.tan(radMax))
        val range = logTanMax - logTanMin
        if (range == 0) 0.0 else (logTan - logTanMin) / range

      case ScaleTransformation.Inverse =>
        // CI/DI scales: log(1/x) = -log(x). Effectively reverses a log scale.
        // P = (log(1/val) - log(1/min)) / (log(1/max) - log(1/min))
        val logInv = Math.log(1.0 / value.doubleValue)
        val logInvMin = Math.log(1.0 / scale.min.doubleValue)
        val logInvMax = Math.log(1.0 / scale.max.doubleValue)
        val range = logInvMax - logInvMin
        if (range == 0) 0.0 else (logInv - logInvMin) / range
    }
  }

  /**
   * Converts a normalized position (0.0 to 1.0) back to a real-world value.
   * 
   * @param position The normalized position.
   * @param scale The scale definition.
   * @return The value at that position.
   */
  def positionToValue(position: Double, scale: Scale): BigDecimal = {
    scale.transformation match {
      case ScaleTransformation.Linear =>
        val range = scale.max - scale.min
        scale.min + (BigDecimal(position) * range)

      case ScaleTransformation.Logarithmic =>
        val logMin = Math.log(scale.min.doubleValue)
        val logMax = Math.log(scale.max.doubleValue)
        val range = logMax - logMin
        val logVal = logMin + (position * range)
        BigDecimal(Math.exp(logVal))

      case ScaleTransformation.Quadratic =>
        positionToValue(position, scale.copy(transformation = ScaleTransformation.Logarithmic))

      case ScaleTransformation.Cubic =>
        positionToValue(position, scale.copy(transformation = ScaleTransformation.Logarithmic))

      case ScaleTransformation.Sine =>
        val radMin = Math.toRadians(scale.min.doubleValue)
        val radMax = Math.toRadians(scale.max.doubleValue)
        val logSinMin = Math.log(Math.sin(radMin))
        val logSinMax = Math.log(Math.sin(radMax))
        val range = logSinMax - logSinMin
        val logSinVal = logSinMin + (position * range)
        val angleRad = Math.asin(Math.exp(logSinVal))
        BigDecimal(Math.toDegrees(angleRad))

      case ScaleTransformation.Tangent =>
        val radMin = Math.toRadians(scale.min.doubleValue)
        val radMax = Math.toRadians(scale.max.doubleValue)
        val logTanMin = Math.log(Math.tan(radMin))
        val logTanMax = Math.log(Math.tan(radMax))
        val range = logTanMax - logTanMin
        val logTanVal = logTanMin + (position * range)
        val angleRad = Math.atan(Math.exp(logTanVal))
        BigDecimal(Math.toDegrees(angleRad))

      case ScaleTransformation.Inverse =>
        val logInvMin = Math.log(1.0 / scale.min.doubleValue)
        val logInvMax = Math.log(1.0 / scale.max.doubleValue)
        val range = logInvMax - logInvMin
        val logInvVal = logInvMin + (position * range)
        BigDecimal(1.0 / Math.exp(logInvVal))
    }
  }
}
