test_that(
  "Deployed apps use the standard renderers of the MIRO version they run with",
  {
    ensureChromote()
    createTestDb()

    # deployed apps remove the data files they import
    testModelPath <- file.path(tempdir(), "pickstock_dashboard")
    copyDirRecursive(file.path(testDir, "model", "pickstock_dashboard"), testModelPath)
    modelDataPath <- file.path(testModelPath, "data_pickstock")
    miroconfPath <- file.path(testModelPath, ".miroconf")
    Sys.setenv(MIRO_MODEL_PATH = file.path(testModelPath, "pickstock.gms"))
    Sys.setenv(MIRO_MODE = "base")

    buildProc <- processx::run(file.path(R.home("bin"), "R"), c("-f", "start-shiny.R"),
      wd = file.path(testDir, ".."), error_on_status = FALSE,
      env = c("current",
        MIRO_BUILD = "true", MIRO_COMPILE_ONLY = "true", RE_SHINY_PATH = ".",
        RE_SHINY_PORT = "9876", R_LIB_PATHS = .libPaths()[[1]]
      )
    )
    expect_identical(buildProc$status, 0L)

    # simulate app deployed with an older MIRO version that stored the dashboard comparison renderer
    local({
      load(miroconfPath)
      expect_false("renderDashboardCompare" %in% customRendererNames)
      renderDashboardCompare <- function(...) stop("Renderer from miroconf was used.")
      customRendererNames <- c(customRendererNames, "renderDashboardCompare")
      save(list = ls(), file = miroconfPath)
    })

    file.copy2(
      file.path(testDir, "data", "pickstock1.gdx"),
      file.path(modelDataPath, "pickstock1.gdx")
    )
    file.copy2(
      file.path(testDir, "data", "pickstock2.gdx"),
      file.path(modelDataPath, "pickstock2.gdx")
    )
    Sys.setenv(MIRO_NO_DEBUG = "true")
    Sys.setenv(MIRO_VERSION_STRING = "2.14.0")

    source(file.path(testDir, "shinytest", "dashboard_comparison_mode_test.R"), local = TRUE)

    unlink(testModelPath, recursive = TRUE, force = TRUE)
    Sys.unsetenv(c("MIRO_MODEL_PATH", "MIRO_MODE", "MIRO_NO_DEBUG", "MIRO_VERSION_STRING"))
  }
)
