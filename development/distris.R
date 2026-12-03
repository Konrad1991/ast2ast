install.packages(".", type = "source", repo = NULL)

tinytest::run_test_file(
  "./inst/tinytest/test_special_functions.R"
)
tinytest::run_test_file(
  "./inst/tinytest/test_density_families.R"
)
tinytest::run_test_file(
  "./inst/tinytest/test_random_families.R"
)
