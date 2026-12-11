library(testthat)

# =============================================================================
# Loading the PanelApp table (puzzlecore_load_panel_app_data(),
# R/puzzlecore_process.R): the rating comes from GEL_Status (3/2/1 =
# Green/Amber/Red) and becomes the Sources value.
# =============================================================================

skip_if_not_installed("data.table")

write_panelapp <- function(rows) {
  f <- tempfile(fileext = ".tsv")
  data.table::fwrite(rows, f, sep = "\t")
  f
}

test_that("the rating comes from GEL_Status, not from the expert reviews in Sources", {
  f <- write_panelapp(data.table::data.table(
    Entity_Name = c("TTPA", "MME", "ACBD5", "BRCA1", "TP53"),
    Sources = c("Victorian Clinical Genetics Services;Expert Review green",
                "Expert Review Green;Expert Review Red;GeneReviews",   # rated Red now
                "Expert list;Expert Review Amber;Expert Review Green",  # rated Green now
                "Expert Review Amber;Royal Melbourne Hospital",
                "Royal Melbourne Hospital"),                            # no expert review
    Level4 = "Panel A",
    Model_Of_Inheritance = "MONOALLELIC, autosomal or pseudoautosomal",
    GEL_Status = c(3L, 1L, 3L, 2L, 1L)
  ))
  on.exit(unlink(f))
  pa <- puzzlecore_load_panel_app_data(f)
  expect_identical(pa$Sources, c("Green", "Red", "Green", "Amber", "Red"))
  expect_identical(pa$GEL_Status, c(3L, 1L, 3L, 2L, 1L))   # column itself kept
})

test_that("a GEL_Status outside 1-3 is left unrated", {
  f <- write_panelapp(data.table::data.table(
    Entity_Name = c("A", "B"), Sources = "Expert Review Green", Level4 = "Panel A",
    Model_Of_Inheritance = "", GEL_Status = c(0L, NA)
  ))
  on.exit(unlink(f))
  expect_identical(puzzlecore_load_panel_app_data(f)$Sources, c(NA_character_, NA_character_))
})

test_that("a file without GEL_Status is not loaded", {
  f <- write_panelapp(data.table::data.table(
    Entity_Name = "A", Sources = "Expert Review Green", Level4 = "Panel A", Model_Of_Inheritance = ""
  ))
  on.exit(unlink(f))
  expect_warning(pa <- puzzlecore_load_panel_app_data(f), "GEL_Status")
  expect_null(pa)
})
