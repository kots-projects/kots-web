package kots.web

import munit.FunSuite

final class StaticPathSuite extends FunSuite {

  private val hostile: List[(String, List[String], PathRefusal)] = List(
    ("parent", List("..", "secret"), PathRefusal.Traversal),
    ("nested parent", List("a", "..", "..", "secret"), PathRefusal.Traversal),
    ("current", List(".", "a"), PathRefusal.Traversal),
    ("encoded dots left decoded", List("..", "etc", "passwd"), PathRefusal.Traversal),
    ("encoded slash", List("..%2f..%2fsecret"), PathRefusal.Encoded),
    ("double encoded", List("%2e%2e", "secret"), PathRefusal.Encoded),
    ("embedded slash", List("a/b"), PathRefusal.Separator),
    ("backslash", List("..\\secret"), PathRefusal.Separator),
    ("backslash alone", List("a\\b.txt"), PathRefusal.Separator),
    ("nul byte", List("a.txt\u0000.png"), PathRefusal.Nul),
    ("leading nul", List("\u0000"), PathRefusal.Nul),
    ("hidden file", List(".env"), PathRefusal.Hidden),
    ("hidden directory", List("site", ".git", "config"), PathRefusal.Hidden),
    ("empty segment", List("a", "", "b"), PathRefusal.Empty),
    ("no segment", Nil, PathRefusal.Empty),
  )

  hostile.foreach { case (name, segments, refusal) =>
    test(s"refuses $name") {
      assertEquals(StaticPath.parse(segments).map(_.segments), Left(refusal))
    }
  }

  test("accepts a plain path") {
    assertEquals(StaticPath.parse(List("css", "app.css")).map(_.segments), Right(List("css", "app.css")))
  }

  test("accepts a dotted name that is not hidden") {
    assertEquals(StaticPath.parse(List("a..b", "c.d.e")).map(_.segments), Right(List("a..b", "c.d.e")))
  }
}
