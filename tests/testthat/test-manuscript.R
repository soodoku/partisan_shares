tex <- readLines(project_file("ms", "main.tex"))
macros <- readLines(table_path("macros.tex"))
defined <- sub("^\\\\newcommand\\{\\\\([A-Za-z]+)\\}.*$", "\\1", macros)

test_that("every macro used in the manuscript is generated, and every generated macro is used", {
  body <- paste(tex[!grepl("^\\\\(usepackage|newcommand|input|documentclass)", tex)], collapse = "\n")
  used <- sub("^\\\\", "", unique(regmatches(body, gregexpr("\\\\[A-Za-z]+", body))[[1]]))
  # Generated macros are camelCase; LaTeX commands in the manuscript are lowercase.
  candidates <- setdiff(used[grepl("[a-z][A-Z]", used)], "TableStyle")
  expect_setequal(setdiff(candidates, defined), character(0))
  expect_setequal(setdiff(defined, used), character(0))
})

test_that("results prose contains no hand-typed decimals other than significance thresholds", {
  # The note on this version quotes the published chapter's numbers on purpose.
  stop_at <- grep("^\\\\section\\*\\{Note on this version\\}", tex)
  body <- tex[seq_len(stop_at - 1)]
  body <- gsub("p<0\\.[0-9]+", "", body[!grepl("^\\\\", body)])
  decimals <- unlist(regmatches(body, gregexpr("[^\\\\{A-Za-z][0-9]+\\.[0-9]+", body)))
  expect_length(decimals, 0)
})

test_that("the base-rate claim counts overestimates and identifies the exception", {
  rates <- read_table("base_rates.csv")
  above <- rates$perceived_base_rate > rates$true_base_rate
  expect_equal(sum(above), 7)
  expect_equal(rates$item[!above], "southern")
  expect_setequal(rates$item[rates$did < 0], c("black", "evangelical"))
  expect_true("\\newcommand{\\baseAboveCount}{seven}" %in% macros)
  expect_true(any(grepl("\\baseAboveCount{}", tex, fixed = TRUE)))
})
