box::use(
  testthat[expect_identical, test_that],
)
box::use(
  app / logic / fasta[fasta_records],
)

test_that("records are joined, and one without a sequence keeps its place", {
  out <- fasta_records(c("lost", ">a first", "AC", "gt", ">b", ">c", "T", ""))
  expect_identical(out$header, c("a first", "b", "c"))
  expect_identical(out$sequence, c("ACgt", "", "T"))
})

test_that("lines without a header give no records", {
  expect_identical(nrow(fasta_records(c("ACGT", ""))), 0L)
  expect_identical(nrow(fasta_records(character(0))), 0L)
})
