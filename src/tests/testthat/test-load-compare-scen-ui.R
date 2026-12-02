test_that(
  "Loading and comparing scenarios works",
  retryUiTest(as.integer(Sys.getenv("MIRO_MAX_RETRIES", "3")), {
    testFiles <- list(
      pickstock = c("csv_upload_test", "gdx_upload_test", "excel_upload_test", "load_from_db_test"),
      transport = c("csv_upload_test", "excel_upload_test", "excel_upload_overwrite_test", "load_from_db_test")
    )
    for (modelToTest in names(testFiles)) {
      testModelPath <- file.path(testDir, "model", modelToTest)
      createTestDb()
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
      for (testFile in testFiles[[modelToTest]]) {
        source(file.path(testDir, "shinytest", paste0(testFile, ".R")), local = TRUE)
      }
    }

    Sys.unsetenv(c("MIRO_MODEL_PATH", "MIRO_DB_PATH", "GMSMODELNAME", "MIRO_MODE"))
  })
)
