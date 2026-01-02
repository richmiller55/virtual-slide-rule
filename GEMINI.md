# Virtual Slide Rule (VSR) Project Context

## Project Overview
This project is a Scala 3 implementation of a "Virtual Slide Rule". Unlike physical slide rules constrained by fixed logarithmic scales, this virtual implementation aims to leverage computational power to offer dynamic scales, arbitrary function calculations ($g(z) = f(x) + h(y)$), and potentially multi-dimensional or complex number operations.

The current implementation provides a basic foundation for simulating slide rule operations (multiplication, division, square, square root) using logarithmic logic.

## Architecture & Design
*   **Language:** Scala 3
*   **Build Tool:** sbt
*   **Design Philosophy:** Functional programming approach, with future plans to integrate SIMD concepts using abstraction/vectorization libraries for performance.
*   **Core Logic:**
    *   `src/main/scala/basic-vsr.scala`: Contains the `VirtualSlideRule` class which implements the mathematical logic (using logs/exponents) and `SlideRuleDemo` for demonstration.
    *   `vsr_design.txt`: detailed design notes exploring advanced concepts like $p$-adic number extensions, specialized scales (trigonometric, probability), and compound slides.

## Building and Running
This is a standard sbt project.

*   **Compile:**
    ```bash
    sbt compile
    ```
*   **Run:**
    ```bash
    sbt run
    ```
    *Note: This typically runs the main entry point. Check `Main.scala` or `SlideRuleDemo` object.*
*   **Test:**
    ```bash
    sbt test
    ```
*   **REPL:**
    ```bash
    sbt console
    ```

## Key Files
*   `build.sbt`: Project configuration and dependencies (includes `munit` for testing).
*   `src/main/scala/basic-vsr.scala`: Primary domain logic for the slide rule operations.
*   `src/main/scala/Main.scala`: Entry point template.
*   `vsr_design.txt`: Conceptual documentation for the project's long-term goals.

## Development Conventions
*   **Style:** Idiomatic Scala 3.
*   **Testing:** Uses `munit` for unit testing.
*   **Future Goals:** The project aims to move towards supporting List/Map operations, Tuples for multiple results, and potentially specialized libraries for vectorized calculations (SIMD) while maintaining functional purity.
