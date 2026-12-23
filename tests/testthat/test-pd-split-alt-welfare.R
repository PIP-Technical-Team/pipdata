# A survey with two welfare types gives two files. Each must carry the name of
# the welfare it holds, whatever the order of the two rows in PFW.

test_that("names follow the welfare type, not the order of the PFW rows", {
  survey <- data.table::data.table(
    welfare = c(1, 2, 3), income = c(10, 20, 30), weight = 1
  )
  main <- list(
    welfare_type = "consumption", is_alt_welf = FALSE,
    cache_id = "PHL_2021_FIES_CON_GPWG"
  )
  alternative <- list(
    welfare_type = "income", is_alt_welf = TRUE, oth_welfare1_var = "income",
    cache_id = "PHL_2021_FIES_INC_GPWG"
  )

  for (rows in list(list(main, alternative), list(alternative, main))) {
    files <- pd_split_alt_welfare(data.table::copy(survey), rows)

    expect_setequal(
      names(files), c("PHL_2021_FIES_CON_GPWG", "PHL_2021_FIES_INC_GPWG")
    )
    consumption <- files$PHL_2021_FIES_CON_GPWG
    income <- files$PHL_2021_FIES_INC_GPWG
    expect_identical(attr(consumption, "welfare_type"), "consumption")
    expect_identical(consumption$welfare, c(1, 2, 3))
    expect_identical(attr(income, "welfare_type"), "income")
    expect_identical(income$welfare, c(10, 20, 30))
  }
})
