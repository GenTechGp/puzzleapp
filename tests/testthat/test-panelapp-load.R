library(testthat)

# =============================================================================
# Loading the PanelApp table (puzzlecore_load_panel_app_data(),
# R/puzzlecore_process.R): the expert-review rating becomes the Sources value.
# =============================================================================

skip_if_not_installed("data.table")

test_that("the rating is kept as Green/Amber/Red whatever its case in the file", {
  f <- tempfile(fileext = ".tsv")
  on.exit(unlink(f))
  data.table::fwrite(data.table::data.table(
    Entity_Name = c("TTPA", "ABCD1", "BRCA1", "MYH7", "TP53"),
    Sources = c("Victorian Clinical Genetics Services;Expert Review green",
                "Expert Review Green",
                "Expert Review Amber;Royal Melbourne Hospital",
                "Expert Review RED",
                "Royal Melbourne Hospital"),
    Level4 = "Panel A",
    Model_Of_Inheritance = "MONOALLELIC, autosomal or pseudoautosomal"
  ), f, sep = "\t")
  pa <- puzzlecore_load_panel_app_data(f)
  expect_identical(pa$Sources, c("Green", "Green", "Amber", "Red", NA))
})
