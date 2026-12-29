package prism.examples

import munit.FunSuite

class PagesGraphLabSuite extends FunSuite {
  test("every single-edge Gray-code transition agrees with independent closure") {
    val states = PagesGraphLab.capture().toMap
    assertEquals(states.size, 32)
    assertEquals(states(0), Set((1L, 2L)))
    assert(states(31).contains((1L, 5L)))
    assert(!states(0).contains((1L, 5L)))
    states.foreach { case (mask, pairs) => assertEquals(pairs, PagesGraphLab.oracle(mask)) }
  }
}
