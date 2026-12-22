# Home tab: the R memory settings line (R_VSIZE, R_NSIZE, set in the
# Dockerfile) and the hover text of "Open new session in new tab".

test_that("the memory settings line shows the values R was started with", {
  withr::local_envvar(R_VSIZE = "8G", R_NSIZE = "40M")
  expect_identical(r_memory_settings_text(), "R memory settings: R_VSIZE = 8G, R_NSIZE = 40M")
})

test_that("unset settings are shown with R's defaults", {
  withr::local_envvar(R_VSIZE = NA, R_NSIZE = NA)
  expect_identical(r_memory_settings_text(),
                   "R memory settings: R_VSIZE not set (R default 6M), R_NSIZE not set (R default 350k)")
})

test_that("the Home tab shows the line and warns on the new-session button", {
  withr::local_envvar(R_VSIZE = "8G", R_NSIZE = NA)
  html <- as.character(home_ui("home"))
  expect_match(html, "R memory settings: R_VSIZE = 8G, R_NSIZE not set (R default 350k)", fixed = TRUE)
  expect_match(html, "title=\"Not ideal: tabs share one R process.", fixed = TRUE)
})
