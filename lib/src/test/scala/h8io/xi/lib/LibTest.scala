package h8io.xi.lib

import h8io.xi.util.BuilderTest

/** Tests of lib's builders, on configs that name them as lib's own `reference.psi` does. */
abstract class LibTest extends BuilderTest {
  protected def header: String = """#include(resource: "reference")*"""
}
