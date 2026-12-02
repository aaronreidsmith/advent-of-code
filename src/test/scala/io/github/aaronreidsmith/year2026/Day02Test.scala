package io.github.aaronreidsmith.year2026

import io.github.aaronreidsmith.BaseTest

class Day02Test extends BaseTest {
  val suite = Suite(
    Seq("obbvb", "roygbv", "vbgyor", "vvvvvv").parsed,
    Seq(16, 11, 30, 35),
    Seq("rybryb", "vrvbvg", "groovyyoyo", "roygbvroygbvroygbv").parsed,
    Seq(32, 33, 55, 103)
  )
}
