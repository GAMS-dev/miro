jsonPath <- file.path("..", "model", "transport", "conf_transport", "transport.json")
configJSON <- suppressWarnings(jsonlite::fromJSON(jsonPath,
  simplifyDataFrame = FALSE,
  simplifyMatrix = FALSE
))

writeConfig <- function() {
  jsonlite::write_json(configJSON, jsonPath,
    pretty = TRUE,
    auto_unbox = TRUE, null = "null"
  )
}

# default = invalid
configJSON[["defCompMode"]] <- "asd"
writeConfig()
app <- AppDriver$new("../../",
  name = "default_compare_test", variant = NULL,
  load_timeout = as.integer(Sys.getenv("MIRO_TEST_LOAD_TIMEOUT", "20000")),
  timeout = as.integer(Sys.getenv("MIRO_TEST_TIMEOUT", "4000"))
)
expect_true(app$get_js("$('#errorMessages').text().startsWith('Invalid defCompMode');"))
app$stop()

# load_pivot_compare_test runs with defCompMode pivot
configJSON[["defCompMode"]] <- "pivot"
writeConfig()
