library(testthat)
library(shiny)
library(data.table)

# Spec rows of numeric inputs with the expression columns that LoadStateSpecification() would add.
mkG <- function(id, label = id, val = "1", min = "0", max = "1000", dec = "0") {
  data.table(
    ID = id, TYPE = "numeric input", REPORTLABEL = label, GUILABEL = label, UNIT = "d", STATUSICON = FALSE,
    VALEXPR = NA_character_, DEFAULTVALUENOTE = NA_character_, MIN = NA_character_, MINNOTE = NA_character_,
    MAX = NA_character_, MAXNOTE = NA_character_, DECDIGITS = dec, OUTOFBOUNDS = "nearest",
    SCFILTER = NA_character_, SCVALUE = NA_character_,
    ExprVAL = val, ExprDEFNOTE = "NA_character_", ExprMIN = min,
    ExprMINNOTE = "NA_character_", ExprMAX = max, ExprMAXNOTE = "NA_character_")
}

# Global spec: O (oral coverage, default 28), L (LAI coverage, default follows O), and thresholds
# Gr < Rd whose limits depend on each other.
global_spec <- function() {
  rbind(
    mkG("O", "Oral coverage period", "28", min = "1"),
    mkG("L", "LAI coverage period", "shiny::reactive(state%>%Get('O'))", min = "1"),
    mkG("Gr", "Green up to", "100", min = "1", max = "shiny::reactive(state%>%Get('Rd') - 1)"),
    mkG("Rd", "Red from", "500", min = "shiny::reactive(state%>%Get('Gr') + 1)")
  )
}

# Ordinary spec: B's default and MAX use a global input (GetGlobal -> globalState%>%Get)
compound_spec <- function() {
  rbind(
    mkG("A", "A", "2"),
    mkG("B", "B", "shiny::reactive(globalState%>%Get('O') * 2)",
        max = "shiny::reactive(globalState%>%Get('L') * 10)")
  )
}

observer_scripts <- function(spec, types) {
  GenerateScriptCreatingObservers(spec, stateObjectName = "MYSTATE", observerTypes = types,
                                  filename = tempfile(fileext = ".R"))
}

test_that("an ordinary state follows global inputs in its default and limits", {
  gspec <- global_spec(); cspec <- compound_spec()
  testServer(function(input, output, session) {
    global <- InitState(gspec, stateId = "stateGlobalTest",
                        scriptsToSource = observer_scripts(gspec, c("resetCount", "default", "min", "max")))
    cpd <- InitState(cspec, stateId = "stateCpd", globalState = global,
                     scriptsToSource = observer_scripts(cspec, c("resetCount", "default", "max")))
  }, {
    session$flushReact()
    expect_identical(cpd$globalState, global)
    expect_equal(Get(cpd, "B"), 56)
    expect_equal(GetMax(cpd, "B"), 280)

    ProcessGuiInputEvent(global, input = NULL, id = "O", inputValue = 10)
    session$flushReact()
    expect_equal(Get(global, "O"), 10)
    expect_equal(Get(cpd, "B"), 20)
    expect_equal(GetSource(cpd, "B"), "Default value")
    expect_equal(GetMax(cpd, "B"), 100)       # L follows O

    # a value typed in the ordinary state is kept when the global input changes
    ProcessGuiInputEvent(cpd, input = NULL, id = "B", inputValue = 7)
    ProcessGuiInputEvent(global, input = NULL, id = "O", inputValue = 15)
    session$flushReact()
    expect_equal(Get(cpd, "B"), 7)
    expect_equal(GetSource(cpd, "B"), "User input")
  })
})

test_that("a global input follows another one by default until the user sets it, and again once cleared", {
  gspec <- global_spec()
  testServer(function(input, output, session) {
    global <- InitState(gspec, stateId = "stateGlobalTest",
                        scriptsToSource = observer_scripts(gspec, c("resetCount", "default", "min", "max")))
  }, {
    session$flushReact()
    expect_equal(Get(global, "L"), 28)
    ProcessGuiInputEvent(global, input = NULL, id = "O", inputValue = 14)
    session$flushReact()
    expect_equal(Get(global, "L"), 14)
    expect_equal(GetSource(global, "L"), "Default value")

    ProcessGuiInputEvent(global, input = NULL, id = "L", inputValue = 7)
    ProcessGuiInputEvent(global, input = NULL, id = "O", inputValue = 21)
    session$flushReact()
    expect_equal(Get(global, "L"), 7)
    expect_equal(GetSource(global, "L"), "User input")

    ProcessGuiInputEvent(global, input = NULL, id = "L", inputValue = NA_real_)
    session$flushReact()
    expect_equal(Get(global, "L"), 21)
    expect_equal(GetSource(global, "L"), "Default value")
  })
})

test_that("limits that depend on each other keep the thresholds ordered", {
  gspec <- global_spec()
  testServer(function(input, output, session) {
    global <- InitState(gspec, stateId = "stateGlobalTest",
                        scriptsToSource = observer_scripts(gspec, c("resetCount", "default", "min", "max")))
  }, {
    session$flushReact()
    ProcessGuiInputEvent(global, input = NULL, id = "Gr", inputValue = 600)   # above Rd = 500
    session$flushReact()
    expect_equal(Get(global, "Gr"), 499)
    ProcessGuiInputEvent(global, input = NULL, id = "Rd", inputValue = 1000)
    session$flushReact()
    ProcessGuiInputEvent(global, input = NULL, id = "Gr", inputValue = 600)
    session$flushReact()
    expect_equal(Get(global, "Gr"), 600)
    ProcessGuiInputEvent(global, input = NULL, id = "Rd", inputValue = 50)    # below Gr
    session$flushReact()
    expect_equal(Get(global, "Rd"), 601)
    expect_lt(Get(global, "Gr"), Get(global, "Rd"))
  })
})

test_that("SetReportInputs applies user inputs, skips defaults and reports what it did", {
  gspec <- global_spec()
  tbl <- data.frame(
    Parameter = c("Some constant", "Oral coverage period", "LAI coverage period", "Green up to", "Red from", NA),
    Value     = c("0.25", "21", "99", "5000", "abc", "1"),
    Unit      = "d",
    Source    = c("Constant", "User input", "Default value", "Report input", "User input", "User input"),
    stringsAsFactors = FALSE)
  testServer(function(input, output, session) {
    global <- InitState(gspec, stateId = "stateGlobalTest",
                        scriptsToSource = observer_scripts(gspec, c("resetCount", "default", "min", "max")))
  }, {
    session$flushReact()
    res <- SetReportInputs(global, tbl)
    session$flushReact()
    expect_equal(nrow(res), 5)                      # the row without a label is dropped
    expect_equal(setNames(res$status, res$label),
                 c("Some constant" = "ignored", "Oral coverage period" = "applied",
                   "LAI coverage period" = "skipped", "Green up to" = "applied", "Red from" = "rejected"))
    expect_match(res$note[res$label == "Red from"], "not a valid numeric input")
    expect_equal(Get(global, "O"), 21)
    expect_equal(GetSource(global, "O"), "User input")
    expect_equal(Get(global, "L"), 21)               # default kept: follows O
    expect_equal(GetSource(global, "L"), "Default value")
    expect_equal(Get(global, "Gr"), 499)             # 5000 validated against MAX = Rd - 1
    expect_equal(GetSource(global, "Gr"), "Report input")
    expect_equal(Get(global, "Rd"), 500)             # rejected: unchanged
  })
})

test_that("consecutive uploads: the second report replaces the first, whatever the order of the rows", {
  gspec <- global_spec()
  mk <- function(vals, src) data.frame(
    Parameter = c("Oral coverage period", "LAI coverage period", "Green up to", "Red from"),
    Value = vals, Source = src, stringsAsFactors = FALSE)
  t1 <- mk(c(10, 50, 100, 500), "User input")
  t2 <- mk(c(28, 28, 700, 900), c("Default value", "Default value", "User input", "User input"))
  testServer(function(input, output, session) {
    global <- InitState(gspec, stateId = "stateGlobalTest",
                        scriptsToSource = observer_scripts(gspec, c("resetCount", "default", "min", "max")))
  }, {
    session$flushReact()
    SetReportInputs(global, t1); session$flushReact()
    expect_equal(c(Get(global, "O"), Get(global, "L"), Get(global, "Gr"), Get(global, "Rd")), c(10, 50, 100, 500))

    res <- SetReportInputs(global, t2); session$flushReact()
    # inputs with source "Default value" in the second report are back to their defaults ...
    expect_equal(Get(global, "O"), 28)
    expect_equal(GetSource(global, "O"), "Default value")
    expect_equal(Get(global, "L"), 28)               # ... and L follows O again
    expect_equal(GetSource(global, "L"), "Default value")
    expect_equal(GetDisplayed(global, "L"), 28)
    # Gr = 700 was above the limit (Rd - 1 = 499) of the first report when it was applied
    expect_equal(Get(global, "Gr"), 700)
    expect_equal(Get(global, "Rd"), 900)
    expect_true(all(res$status[3:4] == "applied"))

    # an input missing from the table is reverted too
    res <- SetReportInputs(global, mk(c(5, NA, 800, 600), "User input")[c(1, 3, 4), ]); session$flushReact()
    expect_equal(Get(global, "O"), 5)
    expect_equal(Get(global, "L"), 5)
    expect_equal(GetSource(global, "L"), "Default value")
    # an inconsistent table (Green up to > Red from): one of them yields, the thresholds stay ordered, and the
    # result says so
    expect_lt(Get(global, "Gr"), Get(global, "Rd"))
    expect_true(any(grepl("changed by the validation", res$note)))

    # revertOthers = FALSE keeps the earlier values
    SetReportInputs(global, mk(c(7, 7, 100, 500), c("User input", "Default value", "User input", "User input")),
                    revertOthers = FALSE); session$flushReact()
    expect_equal(Get(global, "O"), 7)
    expect_equal(Get(global, "L"), 7)   # L is at its default, which follows O
  })
})

test_that("SetReportInputs without a Source column applies every matching row; bad table is an error", {
  gspec <- global_spec()
  testServer(function(input, output, session) {
    global <- InitState(gspec, stateId = "stateGlobalTest",
                        scriptsToSource = observer_scripts(gspec, c("resetCount", "default", "min", "max")))
  }, {
    session$flushReact()
    res <- SetReportInputs(global, data.frame(Parameter = "LAI coverage period", Value = 5))
    session$flushReact()
    expect_equal(res$status, "applied")
    expect_equal(Get(global, "L"), 5)
    expect_equal(GetSource(global, "L"), "Report input")
    expect_error(SetReportInputs(global, data.frame(a = 1)), "must have the columns")
  })
})

test_that("a spec using GetGlobal needs a globalState; without one there is no snapshot", {
  cspec <- compound_spec()
  expect_error(InitState(cspec, stateId = "stateCpd"), "no globalState")
  ClearStateSnapshotCache(disk = FALSE)
  expect_message(snap <- BuildStateSnapshot(cspec), "no globalState was passed")
  expect_null(snap)
})

test_that("snapshots (seed = TRUE) work for specs using GetGlobal, per set of global values (#41)", {
  oldOpt <- options(MMVshiny.snapshotCacheDir = FALSE)
  on.exit(options(oldOpt), add = TRUE)
  ClearStateSnapshotCache(disk = FALSE)
  gspec <- global_spec(); cspec <- compound_spec()
  gscripts <- observer_scripts(gspec, c("resetCount", "default", "min", "max"))
  cscripts <- GenerateScriptCreatingObservers(cspec, stateObjectName = "MYSTATE",
                observerTypes = c("resetCount", "default", "max"), seedable = TRUE,
                filename = tempfile(fileext = ".R"))
  testServer(function(input, output, session) {
    global <- InitState(gspec, stateId = "stateGlobalTest", scriptsToSource = gscripts)
  }, {
    session$flushReact()
    mk <- function(id, seed) InitState(cspec, stateId = id, globalState = global,
                                       scriptsToSource = cscripts, seed = seed)
    live <- mk("live1", FALSE)
    session$flushReact()

    snap <- BuildStateSnapshot(cspec, scriptsToSource = cscripts, globalState = global)
    expect_s3_class(snap, "MMVshinyStateSnapshot")
    expect_identical(BuildStateSnapshot(cspec, scriptsToSource = cscripts, globalState = global), snap)  # cached

    seeded <- mk("seeded1", TRUE)
    expect_true(seeded$seeded)
    session$flushReact()
    for(id in c("A", "B")) {
      expect_equal(Get(seeded, id), Get(live, id))
      expect_equal(GetDisplayed(seeded, id), GetDisplayed(live, id))
      expect_equal(GetSource(seeded, id), GetSource(live, id))
    }
    expect_equal(Get(seeded, "B"), 56)

    # other global values: another snapshot (another key), and the values follow the global input
    ProcessGuiInputEvent(global, input = NULL, id = "O", inputValue = 10)
    session$flushReact()
    snap2 <- BuildStateSnapshot(cspec, scriptsToSource = cscripts, globalState = global)
    expect_false(identical(snap2, snap))
    seeded2 <- mk("seeded2", TRUE)
    expect_true(seeded2$seeded)
    session$flushReact()
    expect_equal(Get(seeded2, "B"), 20)
    expect_equal(GetMax(seeded2, "B"), 100)

    # a global change between seeding and the first flush: the guarded observers re-run
    seeded3 <- mk("seeded3", TRUE)
    ProcessGuiInputEvent(global, input = NULL, id = "O", inputValue = 5)
    session$flushReact()
    expect_equal(Get(seeded3, "B"), 10)
    expect_equal(GetDisplayed(seeded3, "B"), 10)
    expect_equal(GetSource(seeded3, "B"), "Default value")
  })
})

test_that("specs without GetGlobal are unchanged: no global state is needed", {
  spec <- mkG("A", "A", "2")
  expect_false(MMVshiny:::SpecUsesGlobalState(spec))
  testServer(function(input, output, session) {
    s <- InitState(spec, stateId = "stateA", scriptsToSource = observer_scripts(spec, "resetCount"))
  }, {
    session$flushReact()
    expect_null(s$globalState)
    expect_equal(Get(s, "A"), 2)
  })
})

test_that("LoadStateSpecification reads sheets and resolves GetGlobal(), mixed with Get()", {
  skip_if_not_installed("writexl")
  cols <- function(...) data.frame(..., TYPE = "numeric input", stringsAsFactors = FALSE)
  g <- cols(ID = c("O", "L"), VALEXPR = c("28", "reactive({Get(O)})"), DEFAULTVALUENOTE = NA, MIN = NA, MINNOTE = NA,
            MAX = NA, MAXNOTE = NA)
  c1 <- cols(ID = c("A", "B"), VALEXPR = c("2", "reactive({Get(A) * GetGlobal(O) + GetGlobal(L)})"),
             DEFAULTVALUENOTE = NA, MIN = NA, MINNOTE = NA, MAX = c(NA, "reactive({GetGlobal(L)})"), MAXNOTE = NA)
  f <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(list(Sheet1 = c1, Global = g), f)

  gs <- LoadStateSpecification(f, sheet = "Global")
  expect_equal(gs$ID, c("O", "L"))
  expect_equal(gs[ID == "L", ExprVAL], "reactive({state%>%Get('O')})")

  cs <- LoadStateSpecification(f, globalSheet = "Global")
  expect_equal(cs[ID == "B", ExprVAL],
               "reactive({state%>%Get('A') * globalState%>%Get('O') + globalState%>%Get('L')})")
  expect_equal(cs[ID == "B", ExprMAX], "reactive({globalState%>%Get('L')})")
  expect_true(MMVshiny:::SpecUsesGlobalState(cs))
  expect_false(MMVshiny:::SpecUsesGlobalState(gs))

  # GetGlobal() needs the global sheet; unknown ids are reported
  expect_error(LoadStateSpecification(f), "no globalSheet")
  g2 <- g; g2$ID[2] <- "X"
  f2 <- tempfile(fileext = ".xlsx"); writexl::write_xlsx(list(Sheet1 = c1, Global = g2), f2)
  expect_error(LoadStateSpecification(f2, globalSheet = "Global"), "global spec")
  # the global sheet cannot use GetGlobal() itself
  g3 <- g; g3$VALEXPR[2] <- "reactive({GetGlobal(O)})"
  f3 <- tempfile(fileext = ".xlsx"); writexl::write_xlsx(list(Sheet1 = c1, Global = g3), f3)
  expect_error(LoadStateSpecification(f3, sheet = "Global"), "no globalSheet")
  # a workbook with a Global sheet is read as before by default (first sheet)
  expect_equal(LoadStateSpecification(f, globalSheet = "Global")$ID, c("A", "B"))
})

test_that("the displayed value follows the value re-validated after a change of the limits (#40)", {
  spec <- rbind(
    mkG("A", "A", "21"),
    mkG("B", "B", "1", max = "shiny::reactive(state%>%Get('A') * 2)"),
    mkG("K", "K", "1", max = "shiny::reactive(state%>%Get('A') * 2)")
  )
  spec[ID == "K", OUTOFBOUNDS := "keep with error"]
  testServer(function(input, output, session) {
    st <- InitState(spec, stateId = "stateLim",
                    scriptsToSource = observer_scripts(spec, c("resetCount", "default", "min", "max")))
  }, {
    session$flushReact()
    ProcessGuiInputEvent(st, input = NULL, id = "B", inputValue = 42)
    ProcessGuiInputEvent(st, input = NULL, id = "K", inputValue = 42)
    session$flushReact()
    expect_equal(GetDisplayed(st, "B"), 42)

    ProcessGuiInputEvent(st, input = NULL, id = "A", inputValue = 14)   # MAX of B and K becomes 28
    session$flushReact()
    expect_equal(GetMax(st, "B"), 28)
    expect_equal(Get(st, "B"), 28)
    expect_equal(GetDisplayed(st, "B"), 28)
    # keep with error: value and display unchanged, flagged by the status
    expect_equal(Get(st, "K"), 42)
    expect_equal(GetDisplayed(st, "K"), 42)
    expect_match(GetStatus(st, "K")[["validationNote"]], "ERROR")
    # a user entry equal to the stale value is no longer ignored
    ProcessGuiInputEvent(st, input = NULL, id = "B", inputValue = 42)
    session$flushReact()
    expect_equal(Get(st, "B"), 28)
    expect_equal(GetDisplayed(st, "B"), 28)
  })
})
