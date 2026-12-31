box::use(
  shiny[reactive, reactiveVal, testServer],
  testthat[expect_false, expect_match, expect_true, test_that],
  withr[local_tempdir],
)
box::use(
  app / logic / mlst_scheme,
  app / view / database_mlst,
)

# TRUE when the Scheme Setup import form is hidden by its gate.
form_hidden <- function(output) {
  grepl("display: none", paste(unlist(output$scheme_form_gate), collapse = ""), fixed = TRUE)
}

toy_scheme <- function() {
  list(
    loci = "adk",
    profiles = data.frame(st = 1L, locus = "adk", allele = 1L),
    alleles = data.frame(locus = "adk", allele = 1L, sequence = "ATGAAATAA")
  )
}

test_that("without a stored scheme the import form is open", {
  path <- file.path(local_tempdir(), "db.db")
  build_db(path, default_local())

  testServer(database_mlst$server, args = list(db_path = reactive(path)), {
    session$flushReact()
    expect_false(form_hidden(output))
    expect_match(paste(unlist(output$stored_scheme), collapse = ""), "No classical MLST scheme")
  })
})

test_that("a stored scheme is shown in full and the form opens only on replace", {
  path <- file.path(local_tempdir(), "db.db")
  build_db(path, default_local())
  mlst_scheme$store_mlst_scheme(
    path,
    toy_scheme(),
    list(name = "Toy MLST", source = "own", source_label = "Own / in-house scheme")
  )

  testServer(database_mlst$server, args = list(db_path = reactive(path)), {
    session$flushReact()
    shown <- paste(unlist(output$stored_scheme), collapse = "")
    expect_match(shown, "Toy MLST", fixed = TRUE)
    expect_match(shown, "Replace scheme", fixed = TRUE)
    expect_true(form_hidden(output))

    session$setInputs(replace_scheme = 1)
    expect_false(form_hidden(output))

    session$setInputs(cancel_replace_scheme = 1)
    expect_true(form_hidden(output))
  })
})

test_that("Reload Database closes a scheme replacement left open", {
  path <- file.path(local_tempdir(), "db.db")
  build_db(path, default_local())
  mlst_scheme$store_mlst_scheme(path, toy_scheme(), list(name = "Toy MLST"))
  reset <- reactiveVal(0L)

  testServer(
    database_mlst$server,
    args = list(db_path = reactive(path), session_reset = reset),
    {
      session$flushReact()
      session$setInputs(replace_scheme = 1)
      expect_false(form_hidden(output))

      reset(1L)
      session$flushReact()
      expect_true(form_hidden(output))
      expect_match(paste(unlist(output$stored_scheme), collapse = ""), "Replace scheme")
    }
  )
})

test_that("the Typing sidebar's link brings Scheme Setup to the front", {
  path <- file.path(local_tempdir(), "db.db")
  build_db(path, default_local())
  show_setup <- reactiveVal(0L)

  testServer(
    database_mlst$server,
    args = list(db_path = reactive(path), show_setup = show_setup),
    {
      sent <- list()
      # The module's session is a proxy; its messages reach the root one.
      root <- session$rootScope()
      root$sendInputMessage <- function(inputId, message) {
        if (grepl("(^|-)tabs$", inputId)) {
          sent[[length(sent) + 1L]] <<- message
        }
        invisible()
      }
      session$flushReact()
      expect_true(length(sent) == 0L)

      show_setup(1L)
      session$flushReact()
      expect_true(identical(sent, list(list(value = "Scheme Setup"))))
    }
  )
})

test_that("a stored scheme is described before any isolate is called (PB-137)", {
  path <- file.path(local_tempdir(), "db.db")
  build_db(path, list(ref = ref_alleles()))
  info <- list(name = "Toy <MLST>", source_label = "PubMLST", url = "https://pubmlst.org")

  testServer(database_mlst$server, args = list(db_path = reactive(path)), {
    session$flushReact()
    expect_match(output$scheme_table, "once a scheme is added", fixed = TRUE)
    expect_match(paste(unlist(output$allele_info), collapse = ""), "No locus is selected")
  })

  mlst_scheme$store_mlst_scheme(path, toy_scheme(), info)
  testServer(database_mlst$server, args = list(db_path = reactive(path)), {
    session$flushReact()
    shown <- output$scheme_table
    expect_match(shown, "Toy &lt;MLST&gt;", fixed = TRUE)
    expect_match(shown, "1 (adk)", fixed = TRUE)
    expect_match(shown, "holds no isolates yet", fixed = TRUE)
  })
})
