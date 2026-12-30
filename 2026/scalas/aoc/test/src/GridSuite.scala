class GridSuite extends munit.FunSuite:

  val text = """#.#
               |.S.
               |..#""".stripMargin

  val g = Grid.parse(text)

  // Parsing

  test("parse: rows, cols, cells"):
    assertEquals((g.rows, g.cols), (3, 3))
    assertEquals(g(Position(1, 1)), 'S')
    assertEquals(g(2, 2), '#')

  test("parse: trailing newlines and \\r\\n make no extra rows"):
    assertEquals(Grid.parse(text + "\n"), g)
    assertEquals(Grid.parse(text + "\n\n\n"), g)
    assertEquals(Grid.parse(text.replace("\n", "\r\n")), g)

  test("parse: spaces are cells, including at the end of the last row"):
    val s = Grid.parse("a \n b\n  ")
    assertEquals((s.rows, s.cols), (3, 2))
    assertEquals(s(2, 1), ' ')

  test("parse: ragged lines are rejected"):
    intercept[IllegalArgumentException](Grid.parse("ab\nc"))
    intercept[IllegalArgumentException](Grid.parse("ab\n\ncd"))

  test("parse: empty text gives an empty grid"):
    assert(Grid.parse("").isEmpty)
    assert(Grid.parse("\n\n").isEmpty)
    assert(g.nonEmpty)

  test("parse: mkString round-trips"):
    assertEquals(g.mkString(), text)
    assertEquals(Grid.parse(g.mkString()), g)

  test("parse with a mapping function"):
    val digits = Grid.parse("12\n34")(_.asDigit)
    assertEquals(digits(1, 0), 3)
    assertEquals(digits.mkString(), "12\n34")

  test("fromLines: accepts a single-pass Iterator"):
    assertEquals(Grid.fromLines(text.linesIterator), g)

  test("toString: size header, then the cells"):
    assertEquals(g.toString, s"Grid(3x3)\n$text")
    assertEquals(Grid.parse("").toString, "Grid(0x0)")
    assertEquals(Grid.fill(3, 0)('.').toString, "Grid(3x0)")

  // Construction

  test("from: accepts any collection, rejects the wrong count"):
    assertEquals(
      Grid.from(1, 3, List(1, 2, 3)),
      Grid.from(1, 3, Vector(1, 2, 3))
    )
    assertEquals(Grid.from(2, 2, Iterator(1, 2, 3, 4)).row(1), IndexedSeq(3, 4))
    intercept[IllegalArgumentException](Grid.from(2, 2, List(1, 2, 3)))

  test("fromRows: nested Seqs, Lists of Vectors, iterators, arrays"):
    val expected = Grid.from(2, 3, 1 to 6)
    assertEquals(Grid.fromRows(Seq(Seq(1, 2, 3), Seq(4, 5, 6))), expected)
    assertEquals(
      Grid.fromRows(List(Vector(1, 2, 3), Vector(4, 5, 6))),
      expected
    )
    assertEquals(
      Grid.fromRows(Iterator(List(1, 2, 3), List(4, 5, 6))),
      expected
    )
    assertEquals(Grid.fromRows(Array(Array(1, 2, 3), Array(4, 5, 6))), expected)

  test("fromRows: ragged rejected, empty shapes allowed"):
    intercept[IllegalArgumentException](Grid.fromRows(Seq(Seq(1, 2), Seq(3))))
    assert(Grid.fromRows(Seq.empty[Seq[Int]]).isEmpty)
    val noCols = Grid.fromRows(Seq(Seq.empty[Int], Seq.empty[Int]))
    assertEquals((noCols.rows, noCols.cols), (2, 0))

  test("toRows and fromRows round-trip"):
    assertEquals(Grid.fromRows(g.toRows), g)
    assertEquals(
      wide.toRows,
      IndexedSeq("abc".toIndexedSeq, "def".toIndexedSeq)
    )
    assertEquals(Grid.parse("").toRows, IndexedSeq.empty)
    assertEquals(Grid.Mutable.parse("ab").toRows, IndexedSeq("ab".toIndexedSeq))

  val wide = Grid.parse("abc\ndef")

  test("negative sizes rejected before allocating or calling f"):
    intercept[IllegalArgumentException](Grid.fill(-2, -3)(0))
    intercept[IllegalArgumentException](Grid.Mutable.fill(-2, -3)(0))
    intercept[IllegalArgumentException](Grid.Mutable.fill(-1, 2)(0))
    intercept[IllegalArgumentException](Grid.from(-2, -3, 1 to 6))
    intercept[IllegalArgumentException](Grid.Mutable.from(-2, -3, 1 to 6))
    var calls = 0
    intercept[IllegalArgumentException](Grid.tabulate(-2, -3)(_ => calls += 1))
    intercept[IllegalArgumentException](
      Grid.Mutable.tabulate(-2, -3)(_ => calls += 1)
    )
    assertEquals(calls, 0)

  test("negative size error names the size, not a cell count"):
    val e = intercept[IllegalArgumentException](Grid.fill(-2, -3)(0))
    assert(e.getMessage.contains("negative size -2x-3"), e.getMessage)

  test("fill evaluates its value per cell: no shared mutable state"):
    val g = Grid.fill(2, 2)(scala.collection.mutable.Set.empty[Int])
    g(0, 0) += 1
    assert(g(0, 1).isEmpty)
    val m = Grid.Mutable.fill(1, 2)(scala.collection.mutable.Set.empty[Int])
    m(0, 0) += 1
    assert(m(0, 1).isEmpty)
    m.fill(scala.collection.mutable.Set.empty[Int])
    m(0, 0) += 2
    assert(m(0, 1).isEmpty)

  test("fill and tabulate"):
    assertEquals(Grid.fill(2, 3)(0).count(_ == 0), 6)
    assertEquals(
      Grid.tabulate(2, 2)(p => p.row * 10 + p.col).mkString(_.toString + " "),
      "0 1 \n10 11 "
    )

  // Access

  test("apply: out of bounds throws, col = cols does not wrap to next row"):
    intercept[IndexOutOfBoundsException](g(Position(0, 3)))
    intercept[IndexOutOfBoundsException](g(-1, 0))
    intercept[IndexOutOfBoundsException](g(3, 0))

  test("onBorder and isCorner on a 3x3 grid"):
    assertEquals(g.positions.count(g.onBorder), 8)
    assertEquals(
      g.positions.filter(g.isCorner).toSet,
      Set(Position(0, 0), Position(0, 2), Position(2, 0), Position(2, 2))
    )
    assert(!g.onBorder(1, 1))
    assert(g.onBorder(Position(1, 2)) && !g.isCorner(Position(1, 2)))

  test("onBorder and isCorner are false outside the grid"):
    for p <- Seq(
        Position(-1, 0),
        Position(0, 3),
        Position(3, 3),
        Position(-1, -1)
      )
    do
      assert(!g.onBorder(p), p)
      assert(!g.isCorner(p), p)

  test("onBorder and isCorner on thin grids"):
    val line = Grid.fill(1, 4)('.')
    assert(line.positions.forall(line.onBorder))
    assertEquals(line.positions.count(line.isCorner), 2)
    val one = Grid.fill(1, 1)('.')
    assert(one.isCorner(0, 0) && one.onBorder(0, 0))
    val empty = Grid.fill(3, 0)('.')
    assert(!empty.onBorder(0, 0) && !empty.isCorner(0, 0))

  test("get and getOrElse"):
    assertEquals(g.get(Position(1, 1)), Some('S'))
    assertEquals(g.get(0, 3), None)
    assertEquals(g.getOrElse(Position(9, 9), '#'), '#')
    assertEquals(g.getOrElse(1, 1, '#'), 'S')

  test("row and col, out of bounds throws"):
    assertEquals(g.row(1), IndexedSeq('.', 'S', '.'))
    assertEquals(g.col(2), IndexedSeq('#', '.', '#'))
    intercept[IndexOutOfBoundsException](g.row(3))
    intercept[IndexOutOfBoundsException](g.col(3))
    intercept[IndexOutOfBoundsException](g.col(-1))

  test("values, positions, enumerateWithPosition: row-major and reusable"):
    assertEquals(g.values.mkString, text.replace("\n", ""))
    val ps = g.positions
    assertEquals(ps.size, 9)
    assertEquals(ps.size, 9) // a second traversal still sees every cell
    assertEquals(ps(3), Position(1, 0))
    assertEquals(g.enumerateWithPosition(4), Position(1, 1) -> 'S')

  // Neighbours

  test("neighbours4: 4 in the middle, 2 in a corner"):
    assertEquals(g.neighbours4(Position(1, 1)).size, 4)
    assertEquals(
      g.neighbours4(Position(0, 0)).toSet,
      Set(Position(0, 1), Position(1, 0))
    )

  test("neighbours8: 8 in the middle, 3 in a corner, 5 on an edge"):
    assertEquals(g.neighbours8(Position(1, 1)).size, 8)
    assertEquals(
      g.neighbours8(Position(0, 0)).toSet,
      Set(Position(0, 1), Position(1, 0), Position(1, 1))
    )
    assertEquals(g.neighbours8(Position(0, 1)).size, 5)

  test("neighbours are reusable"):
    val ns = g.neighbours4(Position(1, 1))
    assertEquals(ns.size, 4)
    assertEquals(ns.size, 4)

  // Search

  test("find, findAll, count"):
    assertEquals(g.find(_ == 'S'), Some(Position(1, 1)))
    assertEquals(g.find(_ == 'X'), None)
    assertEquals(
      g.findAll(_ == '#').toList,
      List(Position(0, 0), Position(0, 2), Position(2, 2))
    )
    assertEquals(g.count(_ == '.'), 5)

  // Immutable updates

  test("updated and updatedWith: new grid, original unchanged"):
    val h = g.updated(Position(1, 1), '.')
    assertEquals(h(1, 1), '.')
    assertEquals(g(1, 1), 'S')
    assertEquals(g.updatedWith(0, 0)(_.toLower)(0, 0), '#')
    assertEquals(Grid.fill(1, 1)(1).updatedWith(Position(0, 0))(_ + 1)(0, 0), 2)
    intercept[IndexOutOfBoundsException](g.updated(Position(0, 3), '.'))
    intercept[IndexOutOfBoundsException](g.updatedWith(0, 3)(identity))

  test("map and mapWithPosition"):
    assertEquals(g.map(_ == '#').count(identity), 3)
    assertEquals(g.mapWithPosition((p, _) => p.row)(2, 0), 2)

  test("covariance: a grid of a subtype is a GridLike of the supertype"):
    sealed trait Tile
    case object Wall extends Tile
    val walls: Grid[Wall.type] = Grid.fill(1, 2)(Wall)
    val tiles: GridLike[Tile] = walls
    assertEquals(tiles.count(_ == Wall), 2)

  // Rotation and flipping

  test("turns and flips on a non-square grid"):
    assertEquals(wide.turnRight.mkString(), "da\neb\nfc")
    assertEquals(wide.turnLeft.mkString(), "cf\nbe\nad")
    assertEquals(wide.turnAround.mkString(), "fed\ncba")
    assertEquals(wide.flipLeftRight.mkString(), "cba\nfed")
    assertEquals(wide.flipUpDown.mkString(), "def\nabc")
    assertEquals(wide.transpose.mkString(), "ad\nbe\ncf")
    assertEquals(wide.transpose.row(1), wide.col(1))
    assertEquals((wide.turnRight.rows, wide.turnRight.cols), (3, 2))

  test("turn and flip identities"):
    assertEquals(wide.turnRight.turnRight.turnRight.turnRight, wide)
    assertEquals(wide.turnRight.turnLeft, wide)
    assertEquals(wide.turnRight.turnRight, wide.turnAround)
    assertEquals(wide.flipLeftRight.flipLeftRight, wide)
    assertEquals(wide.flipUpDown.flipUpDown, wide)
    assertEquals(wide.flipLeftRight.flipUpDown, wide.turnAround)
    assertEquals(wide.transpose.transpose, wide)
    assertEquals(wide.turnRight.flipLeftRight, wide.transpose)
    assertEquals(wide.turnLeft.flipUpDown, wide.transpose)

  test("turns move cells the same way Position turns do"):
    // turnRight sends (r, c) to (c, rows - 1 - r)
    for (p, v) <- wide.enumerateWithPosition do
      assertEquals(wide.turnRight(p.col, wide.rows - 1 - p.row), v)

  test("orientations: 8 distinct for an asymmetric grid, 1 for a uniform one"):
    assertEquals(wide.orientations.size, 8)
    assertEquals(wide.orientations.distinct.size, 8)
    assertEquals(wide.orientations.head, wide)
    assertEquals(wide.orientations(4), wide.flipLeftRight)
    assertEquals(Grid.fill(2, 2)('.').orientations.distinct.size, 1)

  test("turns and flips on empty and single-cell grids"):
    val empty = Grid.parse("")
    assert(empty.turnRight.isEmpty)
    assert(empty.flipUpDown.isEmpty)
    val one = Grid.parse("x")
    assertEquals(one.orientations.distinct, Seq(one))

  // Mutable

  test("Mutable: update in place with grid(p) = value"):
    val m = Grid.Mutable.parse(text)
    m(Position(1, 1)) = '.'
    m(0, 1) = 'X'
    assertEquals(m(1, 1), '.')
    assertEquals(m(0, 1), 'X')
    intercept[IndexOutOfBoundsException](m(Position(0, 3)) = '.')

  test("Mutable: updateWith and swap"):
    val m = Grid.Mutable.fill(1, 2)(1)
    m.updateWith(0, 0)(_ + 10)
    assertEquals(m.values.toList, List(11, 1))
    m.swap(Position(0, 0), Position(0, 1))
    assertEquals(m.values.toList, List(1, 11))
    intercept[IndexOutOfBoundsException](m.swap(Position(0, 0), Position(0, 2)))

  test("Mutable: toMutable, copy, freeze do not share storage"):
    val m = g.toMutable
    m(Position(0, 0)) = 'X'
    assertEquals(g(0, 0), '#') // original Grid untouched
    val c = m.copy()
    c(Position(0, 0)) = 'Y'
    assertEquals(m(0, 0), 'X') // copy is independent
    val frozen = m.freeze
    m(Position(0, 0)) = 'Z'
    assertEquals(frozen(0, 0), 'X') // freeze is a snapshot

  test("Mutable: values is live"):
    val m = Grid.Mutable.fill(1, 2)(0)
    val vs = m.values
    m(0, 0) = 5
    assertEquals(vs.toList, List(5, 0))

  test("Mutable: fill and mapInPlace, including primitive Char/Int"):
    val m = Grid.Mutable.fill(2, 2)(0)
    m.mapInPlace(_ + 1)
    assertEquals(m.count(_ == 1), 4)
    m.fill(7)
    assertEquals(m.freeze, Grid.fill(2, 2)(7))
    val chars = Grid.Mutable.parse("ab")
    chars.fill('#')
    assertEquals(chars.mkString(), "##")

  test("mutate and withMutable: edit fresh copies, original unchanged"):
    val h = g.mutate { m =>
      m(1, 1) = '.'
      m.swap(Position(0, 0), Position(0, 1))
    }
    assertEquals(h.mkString(), ".##\n...\n..#")
    assertEquals(g.mkString(), text)

    // repeated trials each start from untouched `g` and return any R directly
    val counts = g.positions.map: p =>
      g.withMutable { m =>
        m(p) = '#'
        m.count(_ == '#')
      }
    assertEquals(counts.toVector, Vector(3, 4, 3, 4, 4, 4, 4, 4, 3))
    assertEquals(g.mkString(), text)
    assertEquals(Grid.parse("").withMutable(_.size), 0)

  test("Mutable: tabulate matches Grid.tabulate, rejects negative sizes"):
    val f = (p: Position) => p.row * 10 + p.col
    assertEquals(Grid.Mutable.tabulate(2, 3)(f).freeze, Grid.tabulate(2, 3)(f))
    assert(Grid.Mutable.tabulate(0, 5)(f).isEmpty)
    intercept[IllegalArgumentException](Grid.Mutable.tabulate(-1, 2)(f))

  test("Mutable: fromRows with Seqs and arrays, ragged rejected"):
    val expected = Grid.from(2, 2, List(1, 2, 3, 4))
    assertEquals(
      Grid.Mutable.fromRows(Seq(Seq(1, 2), Seq(3, 4))).freeze,
      expected
    )
    assertEquals(
      Grid.Mutable.fromRows(Array(Array(1, 2), Array(3, 4))).freeze,
      expected
    )
    intercept[IllegalArgumentException](
      Grid.Mutable.fromRows(Seq(Seq(1, 2), Seq(3)))
    )

  test("Mutable: fromRows copies, the source array stays independent"):
    val src = Array(Array(1, 2))
    val m = Grid.Mutable.fromRows(src)
    m(0, 0) = 9
    assertEquals(src(0)(0), 1)
    src(0)(1) = 7
    assertEquals(m(0, 1), 2)

  test("Mutable: round-trips through freeze, maps chars, rejects ragged lines"):
    assertEquals(Grid.Mutable.parse(text).freeze, g)
    assertEquals(Grid.Mutable.fromLines(text.linesIterator).freeze, g)
    assertEquals(
      Grid.Mutable.parse("12\r\n34\n\n")(_.asDigit).freeze,
      Grid.from(2, 2, Seq(1, 2, 3, 4))
    )
    assert(Grid.Mutable.parse("").isEmpty)
    assert(Grid.Mutable.fromLines(Nil).isEmpty)
    assertEquals(Grid.Mutable.parse("a \nb ").col(1), IndexedSeq(' ', ' '))
    intercept[IllegalArgumentException](Grid.Mutable.fromLines(Seq("ab", "c")))
    intercept[IllegalArgumentException](Grid.Mutable.parse("ab\nc"))

  // flood / floodFrom / components / regions*

  test("flood: 4-way by default, diagonals opt-in, start always included"):
    val g = Grid.parse(".#.\n#.#\n.#.")
    val open = (p: Position) => g(p) == '.'
    assertEquals(g.flood(Position(1, 1))(open), Set(Position(1, 1)))
    assertEquals(g.flood(Position(1, 1), diagonals = true)(open).size, 5)
    assertEquals( // start kept even though it is '#'; pred only gates steps
      g.flood(Position(0, 1))(open),
      Set(Position(0, 1), Position(0, 0), Position(0, 2), Position(1, 1))
    )
    assertEquals(g.flood(Position(0, 0))(_ => true), g.positions.toSet)

  test("flood: outside start gives empty, never leaves the grid"):
    val g = Grid.fill(2, 3)('.')
    assertEquals(g.flood(Position(-1, 0))(_ => true), Set.empty[Position])
    assertEquals(g.flood(Position(2, 0))(_ => true), Set.empty[Position])
    assert(
      g.flood(Position(0, 0), diagonals = true)(_ => true)
        .forall(g.contains)
    )

  test("one cell's region is flood with an equality predicate"):
    val g = Grid.parse("AAB\nABB\nCCB\nAAB")
    val regionOf = (p: Position) => g.flood(p)(q => g(q) == g(p))
    assertEquals(
      regionOf(Position(0, 0)),
      Set(Position(0, 0), Position(0, 1), Position(1, 0))
    )
    assertEquals(regionOf(Position(0, 2)).size, 5)
    assertEquals(
      regionOf(Position(3, 0)),
      Set(Position(3, 0), Position(3, 1))
    ) // other A island
    assertEquals(
      regionOf(Position(9, 9)),
      Set.empty[Position]
    ) // outside: no throw
    for r <- g.regions; p <- r do assertEquals(regionOf(p), r, p)

  test("regionsBy: different values with the same key join, start-independent"):
    val g = Grid.parse("#X.\n#..\n.X#")
    val isWall = (p: Position) => g(p) == '#' || g(p) == 'X'
    val rs = g.regionsBy(isWall)
    assertEquals(rs.head, Set(Position(0, 0), Position(0, 1), Position(1, 0)))
    for r <- rs; p <- r do
      assertEquals(g.flood(p)(q => isWall(q) == isWall(p)), r, p)

  test("regionsBy: a partition, row-major by first cell"):
    val g = Grid.parse("AAB\nABB\nCCB\nAAB")
    val rs = g.regions
    assertEquals(rs.map(r => g(r.head)), Seq('A', 'B', 'C', 'A'))
    assertEquals(rs.map(_.size), Seq(3, 5, 2, 2))
    assertEquals(rs.map(_.size).sum, g.size)
    assertEquals(rs.flatten.toSet, g.positions.toSet)
    assertEquals(g.regionsBy(_ => 0), Seq(g.positions.toSet))
    assertEquals(Grid.parse("").regionsBy(_ => 0), Seq.empty)

  test("flood and regions also work on Mutable"):
    val m = Grid.Mutable.parse("AAB\nABB")
    assertEquals(m.flood(Position(0, 0))(m(_) == 'A').size, 3)
    m(1, 1) = 'A'
    assertEquals(m.flood(Position(0, 0))(m(_) == 'A').size, 4)

  test("floodFrom: border seeds fill the outside, not inside a loop"):
    val g = Grid.parse(".....\n.###.\n.#.#.\n.###.\n.....")
    val open = (p: Position) => g(p) == '.'
    val outside = g.floodFrom(g.positions.filter(g.onBorder).filter(open))(open)
    assertEquals(outside.size, 16)
    assert(!outside.contains(Position(2, 2)))
    assertEquals(
      g.floodFrom(Iterator(Position(-1, 0), Position(2, 2)))(open),
      Set(Position(2, 2))
    )
    assertEquals(g.floodFrom(Nil)(open), Set.empty[Position])
    for p <- g.positions do
      assertEquals(g.flood(p)(open), g.floodFrom(Seq(p))(open), p)

  test("regions* with diagonals: 8-connected components"):
    val g = Grid.parse("A.A\n.A.\nA.A")
    assertEquals(g.flood(Position(0, 0))(g(_) == 'A').size, 1)
    assertEquals(g.flood(Position(0, 0), diagonals = true)(g(_) == 'A').size, 5)
    assertEquals(g.regions.size, 9)
    assertEquals(g.regions(diagonals = true).map(_.size), Seq(5, 4))
    assertEquals(g.regions(false), g.regions)
    assertEquals(g.regions(true), g.regionsBy(g(_), diagonals = true))
    assertEquals(g.regionsBy(_ => 0, diagonals = true), Seq(g.positions.toSet))
    assertEquals(
      g.regionsBy(g(_) == '.', diagonals = true).map(_.size),
      Seq(5, 4)
    ) // A's first: (0,0)

  test("painting a flood: the documented Grid and Mutable idioms"):
    val g = Grid.parse("..#\n.##\n#..")
    val p = Position(0, 0)
    val expected = Grid.parse("XX#\nX##\n#..")
    val painted = g.mutate(m => for q <- g.flood(p)(g(_) == '.') do m(q) = 'X')
    assertEquals(painted, expected)
    assertEquals(g, Grid.parse("..#\n.##\n#..")) // original untouched
    val m = g.toMutable
    for q <- m.flood(p)(m(_) == '.') do m(q) = 'X'
    assertEquals(m.freeze, expected)

  test("regionsBy: the key can use the position, not just the value"):
    val g = Grid.fill(4, 4)('.')
    val halves = g.regionsBy(_.row < 2)
    assertEquals(halves.map(_.size), Seq(8, 8))
    val quadrants = g.regionsBy(p => (p.row / 2, p.col / 2))
    assertEquals(quadrants.size, 4)
    assert(quadrants.forall(_.size == 4))
    // value and place together: same letter, split by a column cut
    val h = Grid.parse("AAAA\nAAAA")
    assertEquals(h.regionsBy(p => (h(p), p.col < 2)).map(_.size), Seq(4, 4))

  test("regionsWhere: only cells passing pred, failing cells separate"):
    val g = Grid.parse("AB.\n..C\nDD.")
    val filled = (p: Position) => g(p) != '.'
    assertEquals(g.regionsWhere(filled).map(_.size), Seq(2, 1, 2)) // AB, C, DD
    assert(g.regionsWhere(filled).flatten.forall(filled))
    assertEquals(
      g.regionsWhere(filled, diagonals = true).map(_.size),
      Seq(5)
    ) // C touches B and D diagonally
    assertEquals(g.regionsWhere(_ => false), Seq.empty)
    assertEquals(g.regionsWhere(_ => true), Seq(g.positions.toSet))
    // same as grouping by the predicate and keeping the `true` groups
    assertEquals(
      g.regionsWhere(filled),
      g.regionsBy(filled).filter(r => filled(r.head))
    )

  test("components: pairwise links, e.g. pipes that point at each other"):
    import Direction.*
    val ends: Char => Set[Direction] = {
      case 'F' => Set(Down, Right); case '-' => Set(Left, Right);
      case '7' => Set(Down, Left)
      case '|' => Set(Up, Down); case 'L'    => Set(Up, Right);
      case 'J' => Set(Up, Left)
      case _   => Set.empty
    }
    val g = Grid.parse(
      "F7\nLJ\nF7\nLJ"
    ) // two loops stacked: J/F touch but don't link
    val isPipe = (p: Position) => ends(g(p)).nonEmpty
    val linked = (p: Position, q: Position) =>
      p.directionTo(q).exists(d => ends(g(p))(d) && ends(g(q))(d.opposite))
    assertEquals(
      g.components(g.positions.filter(isPipe))(linked).map(_.size),
      Seq(4, 4)
    )
    assertEquals(
      g.regionsWhere(isPipe).map(_.size),
      Seq(8)
    ) // per-cell pred can't see links
    assertEquals(g.components(Seq(Position(9, 9)))(linked), Seq.empty)

  test("components: regions* are special cases"):
    val g = Grid.parse("AB.\n..C\nDD.")
    val filled = (p: Position) => g(p) != '.'
    assertEquals(
      g.regionsWhere(filled),
      g.components(g.positions.filter(filled))((_, q) => filled(q))
    )
    assertEquals(g.regions, g.components(g.positions)((p, q) => g(p) == g(q)))

  test("components(linked): every cell, all call shapes compile"):
    val g = Grid.parse("AB.\n..C\nDD.")
    val same = (p: Position, q: Position) => g(p) == g(q)
    assertEquals(g.components(same), g.regions)
    assertEquals(g.components((p, q) => g(p) == g(q)), g.regions)
    assertEquals(
      g.components: (p, q) =>
        g(p) == g(q),
      g.regions
    )
    assertEquals(
      g.components(g.positions)(same),
      g.components(same)
    ) // starts form still resolves
    assertEquals(Grid.parse("").components(same), Seq.empty)

  test("components(diagonals)(linked): 8-way over every cell"):
    val g = Grid.parse("A.A\n.A.\nA.A")
    val same = (p: Position, q: Position) => g(p) == g(q)
    assertEquals(
      g.components(diagonals = true)(same),
      g.regions(diagonals = true)
    )
    assertEquals(g.components(true)(same).map(_.size), Seq(5, 4))
    assertEquals(g.components(false)(same), g.components(same))
    assertEquals(
      g.components(diagonals = true)(same),
      g.components(g.positions, diagonals = true)(same)
    )

  test("idOf / positionOf: row-major, inverse, checked"):
    val g = Grid.fill(3, 4)('.')
    assertEquals(g.idOf(Position(0, 0)), 0)
    assertEquals(g.idOf(Position(1, 2)), 6)
    assertEquals(g.positions.map(g.idOf).toVector, (0 until g.size).toVector)
    for i <- 0 until g.size do assertEquals(g.idOf(g.positionOf(i)), i)
    intercept[IndexOutOfBoundsException](
      g.idOf(Position(0, 4))
    ) // would alias (1, 0)
    intercept[IndexOutOfBoundsException](g.idOf(Position(-1, 0)))
    for p <- g.positions do assertEquals(g.idOf(p.row, p.col), g.idOf(p))
    intercept[IndexOutOfBoundsException](g.idOf(0, 4))
    intercept[IndexOutOfBoundsException](g.idOf(3, 0))
    intercept[IndexOutOfBoundsException](g.positionOf(12))
    intercept[IndexOutOfBoundsException](g.positionOf(-1))
    val m = g.toMutable
    assertEquals(m.idOf(Position(2, 3)), 11)
    val ds = DisjointSet.Ints(g.size)
    ds.union(g.idOf(Position(0, 0)), g.idOf(Position(2, 3)))
    assert(ds.connected(0, 11))
