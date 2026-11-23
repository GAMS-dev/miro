test_that(
  "Language tests work",
  retryUiTest(as.integer(Sys.getenv("MIRO_MAX_RETRIES", "3")), {
    modelsToTest <- c("pickstock")
    # es last: lang_test_custom.R takes its snapshot name from MIRO_LANG
    langsToTest <- c("de", "cn", "es")

    createTestDb()
    # END setup

    errMsg <- NULL
    for (langToTest in langsToTest) {
      Sys.setenv(MIRO_LANG = langToTest)
      for (modelToTest in modelsToTest) {
        testModelPath <- file.path(testDir, "model", modelToTest)
        Sys.setenv(MIRO_MODEL_PATH = file.path(
          testModelPath,
          paste0(modelToTest, ".gms")
        ))
        Sys.setenv(GMSMODELNAME = modelToTest)
        Sys.setenv(MIRO_MODE = "base")

        if (dir.exists(file.path(testModelPath, paste0("data_", modelToTest))) &&
          unlink(file.path(testModelPath, paste0("data_", modelToTest)),
            recursive = TRUE, force = TRUE
          ) != 0L) {
          warning(sprintf("Couldn't remove data dir of model: '%s'", modelToTest))
        }
        source(file.path(testDir, "shinytest", "lang_test.R"), local = TRUE)
      }
    }

    # custom language file
    testModelPath <- file.path(testDir, "model", "pickstock")
    configJSONFileName <- file.path(
      testDir, "model", "pickstock", "conf_pickstock", "pickstock.json"
    )
    file.copy(configJSONFileName, file.path(
      dirname(configJSONFileName), "pickstock_tmp.json"
    ), overwrite = TRUE)
    configJSON <- suppressWarnings(jsonlite::fromJSON(configJSONFileName,
      simplifyDataFrame = FALSE,
      simplifyMatrix = FALSE
    ))
    configJSON$customLanguage <- "customlang"
    jsonlite::write_json(configJSON, configJSONFileName, pretty = TRUE, auto_unbox = TRUE, null = "null")
    source(file.path(testDir, "shinytest", "lang_test_custom.R"), local = TRUE)
    file.rename(
      file.path(dirname(configJSONFileName), "pickstock_tmp.json"),
      file.path(dirname(configJSONFileName), "pickstock.json")
    )
    Sys.unsetenv(c("MIRO_MODEL_PATH", "MIRO_DB_PATH", "GMSMODELNAME", "MIRO_LANG", "MIRO_MODE"))
  })
)
