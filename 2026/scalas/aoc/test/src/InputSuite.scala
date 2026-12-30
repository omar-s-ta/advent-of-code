class InputSuite extends munit.FunSuite:

  test(
    "Inline: normalises CRLF, drops trailing newlines, keeps trailing spaces"
  ):
    val in = Input.Inline("a  \r\n\r\nb \n\n\n")
    assertEquals(in.raw, "a  \n\nb ")
    assertEquals(in.lines, Vector("a  ", "", "b "))
    assertEquals(in.nonEmptyLines, Vector("a  ", "b "))

  test("Inline: empty and all-newline inputs yield empty raw and lines"):
    for empty <- Seq(Input.Inline(""), Input.Inline("\n\r\n\n")) do
      assertEquals(empty.raw, "")
      assertEquals(empty.lines, Vector.empty)
      assertEquals(empty.nonEmptyLines, Vector.empty)

  test(
    "pick: Sample and Inline choose sample lazily; Real chooses real lazily"
  ):
    var realEvaluated = false
    assertEquals(
      Input.Inline("x").pick("sample", { realEvaluated = true; "real" }),
      "sample"
    )
    assertEquals(
      Input
        .Sample("sample01.txt")
        .pick("sample", { realEvaluated = true; "real" }),
      "sample"
    )
    assert(!realEvaluated)

    var sampleEvaluated = false
    assertEquals(
      Input
        .Real("day01.txt")
        .pick({ sampleEvaluated = true; "sample" }, "real"),
      "real"
    )
    assert(!sampleEvaluated)
