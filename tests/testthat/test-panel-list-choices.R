library(testthat)

# =============================================================================
# PanelApp list dropdowns (Filter tab): each list's label carries its gene
# count, while the value stays the list name (panel_list_choices(),
# R/filterServer.R).
# =============================================================================

skip_if_not_installed("data.table")

test_that("labels carry the gene count, values stay the list names, in file order", {
  pa <- data.table::data.table(
    Level4      = c("Epilepsy", "Epilepsy", "Epilepsy", "Cardiac", "Cardiac"),
    Entity_Name = c("SCN1A", "SCN1A", "KCNQ2", "MYH7", "TTN"),   # SCN1A listed twice
    Sources     = c("Green", "Green", "Amber", "Green", "Red")
  )
  choices <- panel_list_choices(pa)
  expect_identical(unname(choices), c("", "Epilepsy", "Cardiac"))
  expect_identical(names(choices), c("", "Epilepsy (2)", "Cardiac (2)"))
})

test_that("a list with one gene and an empty table both work", {
  pa <- data.table::data.table(Level4 = "Single", Entity_Name = "BRCA1", Sources = "Green")
  expect_identical(names(panel_list_choices(pa)), c("", "Single (1)"))
  expect_identical(unname(panel_list_choices(pa[0])), "")
})
