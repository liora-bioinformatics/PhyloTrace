box::use(
  testthat[expect_match, expect_no_match, test_that],
)
box::use(
  app / logic / note_markdown[note_html],
)

html <- function(x) as.character(note_html(x))

test_that("Markdown is rendered", {
  expect_match(html("# Title\n\n**b** and\n- item"), "<h1>Title</h1>", fixed = TRUE)
  expect_match(html("**b**"), "<strong>b</strong>", fixed = TRUE)
  expect_match(html("> quoted"), "<blockquote>", fixed = TRUE)
  expect_match(
    html("[site](https://example.org)"),
    'target="_blank" rel="noopener noreferrer" href="https://example.org"',
    fixed = TRUE
  )
  for (x in c("<https://example.org>", "[x](<https://example.org>)")) {
    expect_match(html(x), 'href="https://example.org"', fixed = TRUE)
  }
  expect_match(html("`p < 0.05`"), "<code>p &lt; 0.05</code>", fixed = TRUE)
})

test_that("nothing active gets through", {
  hostile <- c(
    "<script>alert(1)</script>",
    "<img src=x onerror=alert(1)>",
    "a <b onclick='x()'>b</b>",
    "[x](javascript:alert(1))",
    "[x](JaVaScRiPt:alert(1))",
    "[x](java&#115;cript:alert(1))",
    "[x](data:text/html;base64,AAAA)",
    "<javascript:alert(1)>",
    "<https://e.org/<script>alert(1)</script>>",
    "![x](https://example.org/track.png)",
    "![x](https://example.org/a.png \"t\")",
    "[x]: javascript:alert(1)\n\n[x]",
    "[a](https://e.org/\"onmouseover=alert(1))"
  )
  for (x in hostile) {
    out <- html(x)
    expect_no_match(out, "<(script|img|b)\\b", ignore.case = TRUE)
    expect_no_match(out, "href=\"(?!https?://|mailto:)", perl = TRUE)
    expect_no_match(out, "<[^>]*\"\\s*on[a-z]+=", perl = TRUE)
  }
  expect_match(html("<script>"), "&lt;script&gt;", fixed = TRUE)
})

test_that("a link's tooltip is its true address", {
  out <- html('[who.int](https://evil.example "https://who.int")')
  expect_match(out, 'title="https://evil.example"', fixed = TRUE)
  expect_no_match(out, 'title="https://who.int"', fixed = TRUE)
})
