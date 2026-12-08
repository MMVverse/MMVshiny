library(testthat)
library(shiny)
library(data.table)

# The spec: W has limits, L's default follows W, N has no default
report_spec <- function() {
  rbind(
    mkInput("W", "Weight (kg)", "70", min = "0", max = "200", dec = "1"),
    mkInput("L", "Length", "shiny::reactive(state%>%Get('W') * 2)", min = "0"),
    mkInput("N", "Nothing", "NA_real_"),
    mkInput("T", "Text", "'QD'", type = "text input"),
    mkInput("R", "Radio", "'QD'", type = "radio input", radio = "QD:BID")
  )
}

report_table <- function() {
  data.frame(
    Parameter = c("Weight (kg)", "Length", "Nothing", "Text", "Radio", "Not an input", NA),
    Inputted  = c("65.5", NA, NA, "hello", "BID", "1", "1"),
    Validated = c("65.5", "131", NA, "hello", "BID", "1", "1"),
    Unit = "x",
    Source = c("User input", "Default value", "Default value", "User input", "User input", "User input", "User input"),
    stringsAsFactors = FALSE)
}

# The loop of the upload code of the apps (MMVSola, MMVFree, GHFree, GHSola), verbatim except the data.table
# indexing of the table, as the reference for SetReportInputs()
reference_loop <- function(state, df, legacy = identity) {
  for(i in seq_len(nrow(df))) {
    param <- legacy(df$Parameter[i])
    inputted <- as.character(df$Inputted[i])
    validated <- as.character(df$Validated[i])
    source <- as.character(df$Source[i])
    if(isTRUE(param %in% state$spec$REPORTLABEL)) {
      id <- state$spec[REPORTLABEL == param, ID]
      if(GetType(state, id) == "numeric input") {
        inputted <- eval(parse(text = paste0("as.numeric(c(",inputted,"))")))
        validated <- eval(parse(text = paste0("as.numeric(c(",validated,"))")))
      }
      if(length(inputted)>0 && !isTRUE(all(is.na(inputted)))) {
        SetEvent(state, id, "REPORT")
        SetStatus(state, id, reportSource = source)
        SetReportInput(state, id, inputted, flagSynchronous = TRUE)
      } else if(length(validated) > 0) {
        SetEvent(state, id, "REPORT")
        SetStatus(state, id, reportSource = source)
        SetReportInput(state, id, validated, flagSynchronous = TRUE)
      }
    }
  }
}

state_summary <- function(s) {
  lapply(setNames(s$spec$ID, s$spec$ID), function(id) {
    list(value = Get(s, id), displayed = GetDisplayed(s, id), source = GetSource(s, id),
         note = GetStatus(s, id)[["validationNote"]], event = GetEvent(s, id))
  })
}

test_that("SetReportInputs gives the same state as the loop of the apps", {
  spec <- report_spec(); scripts <- mkObservers(spec)
  testServer(function(input, output, session) {
    a <- InitState(spec, stateId = "stateRef", scriptsToSource = scripts)
    b <- InitState(spec, stateId = "stateNew", scriptsToSource = scripts)
  }, {
    session$flushReact()
    df <- report_table()
    reference_loop(a, df)
    res <- SetReportInputs(b, df, inputtedCol = "Inputted", validatedCol = "Validated")
    expect_equal(state_summary(b), state_summary(a))
    session$flushReact()
    expect_equal(state_summary(b), state_summary(a))

    expect_equal(Get(b, "W"), 65.5)
    expect_equal(GetSource(b, "L"), "Default value")
    expect_equal(Get(b, "L"), 131)
    expect_equal(setNames(res$status, res$label),
                 c("Weight (kg)" = "applied", Length = "applied", Nothing = "applied", Text = "applied",
                   Radio = "applied", "Not an input" = "ignored"))   # the row without a label is dropped

    # a value with source "Default value" stays a default: it follows the input it depends on
    for(s in list(a, b)) ProcessGuiInputEvent(s, input = NULL, id = "W", inputValue = 100)
    session$flushReact()
    expect_equal(Get(b, "L"), 200)
    expect_equal(state_summary(b), state_summary(a))
  })
})

test_that("SetReportInputs: legacy labels, no validated column, no source column, errors", {
  spec <- report_spec(); scripts <- mkObservers(spec)
  testServer(function(input, output, session) {
    a <- InitState(spec, stateId = "stateRef", scriptsToSource = scripts)
    b <- InitState(spec, stateId = "stateNew", scriptsToSource = scripts)
    c <- InitState(spec, stateId = "stateC", scriptsToSource = scripts)
  }, {
    session$flushReact()
    legacy <- function(x) ifelse(x == "Old weight", "Weight (kg)", x)
    df <- data.frame(Parameter = c("Old weight", "Text"), Inputted = c("80", "abc"),
                     Validated = c("80", "abc"), Source = "User input", stringsAsFactors = FALSE)
    reference_loop(a, df, legacy)
    SetReportInputs(b, df, validatedCol = "Validated", labelMap = legacy)
    expect_equal(state_summary(b), state_summary(a))

    res <- SetReportInputs(c, data.frame(Parameter = c("Weight (kg)", "Length", "Text"),
                                         Value = c(12, "abc", "x")), inputtedCol = "Value")
    session$flushReact()
    expect_equal(res$status, c("applied", "rejected", "applied"))
    expect_match(res$note[2], "not a valid numeric")
    expect_equal(Get(c, "W"), 12)
    expect_equal(GetSource(c, "W"), "Report input")      # no Source column
    expect_equal(Get(c, "L"), 24)                         # rejected: unchanged default
    expect_error(SetReportInputs(c, data.frame(Parameter = "Length", Value = "abc"),
                                 inputtedCol = "Value", stopOnError = TRUE), "not a valid numeric")
    expect_error(SetReportInputs(c, data.frame(a = 1)), "must have the columns")
  })
})

test_that("SetReportInputs never evaluates the text of the table", {
  spec <- report_spec()
  testServer(function(input, output, session) {
    s <- InitState(spec, stateId = "stateS", scriptsToSource = mkObservers(spec))
  }, {
    session$flushReact()
    marker <- tempfile()
    res <- SetReportInputs(s, data.frame(Parameter = "Weight (kg)",
                                         Inputted = paste0("{file.create('", marker, "); 1}")),
                           validatedCol = NULL, sourceCol = "none")
    expect_equal(res$status, "rejected")
    expect_false(file.exists(marker))
    expect_equal(Get(s, "W"), 70)
  })
})

test_that("ParseReportValue parses by the type of the input", {
  p <- MMVshiny:::ParseReportValue
  expect_equal(p(1.5, "numeric input"), 1.5)
  expect_equal(p("2.5", "numeric input"), 2.5)
  expect_equal(p("1, 2,3", "numeric input"), c(1, 2, 3))
  expect_equal(p("c(1, 2)", "numeric input"), c(1, 2))
  expect_equal(p("1e-3", "numeric input"), 0.001)
  expect_equal(p("NA", "numeric input"), NA_real_)
  expect_equal(p(NA, "numeric input"), NA_real_)
  expect_equal(p("", "numeric input"), numeric(0))
  expect_error(p("abc", "numeric input"), "not a valid numeric")
  expect_equal(p("TRUE", "checkbox input"), TRUE)
  expect_equal(p(3, "text input"), "3")
})

test_that("LoadStateSpecification reads another sheet of the workbook", {
  skip_if_not_installed("writexl")
  base <- data.frame(ID = "A", TYPE = "numeric input", VALEXPR = "1", DEFAULTVALUENOTE = NA, MIN = "0", MINNOTE = NA,
                     MAX = "10", MAXNOTE = NA, DECDIGITS = 1, OUTOFBOUNDS = "nearest", stringsAsFactors = FALSE)
  glob <- base; glob$ID <- c("G")
  f <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(list(Sheet1 = base, Global = glob), f)
  expect_equal(LoadStateSpecification(f)$ID, "A")
  expect_equal(LoadStateSpecification(f, sheet = "Global")$ID, "G")
  expect_equal(LoadStateSpecification(f, sheet = 2)$ID, "G")
})

test_that("a state created from another state's spec follows the active global state through a pointer", {
  # The pattern used by the demo app: states reach the global state through a reactive in listObjects
  gspec <- rbind(mkInput("O", "Oral", "28", min = "1"),
                 mkInput("L", "LAI", "shiny::reactive(state%>%Get('O'))", min = "1"))
  cspec <- mkInput("B", "B", "shiny::reactive(state$globalState()$O() * 2)")
  gscripts <- c(GenerateScriptCreatingReactives(gspec, stateObjectName = "MYSTATE", filename = tempfile(fileext = ".R")),
                mkObservers(gspec, c("resetCount", "default")))
  testServer(function(input, output, session) {
    gRV <- reactiveVal(InitState(gspec, stateId = "stateG1", scriptsToSource = gscripts))
    globalState <- reactive(gRV())
    cpd <- InitState(cspec, stateId = "stateC", listObjects = list(globalState = globalState),
                     scriptsToSource = mkObservers(cspec, c("resetCount", "default")))
  }, {
    session$flushReact()
    expect_equal(Get(cpd, "B"), 56)
    # a report is applied to a fresh global state, which then replaces the active one
    new <- InitState(gspec, stateId = "stateG2", scriptsToSource = gscripts)
    SetReportInputs(new, data.frame(Parameter = c("Oral", "LAI"), Value = c(10, 5),
                                    Source = c("User input", "Default value")),
                    inputtedCol = "Value")
    gRV(new)
    session$flushReact()
    expect_equal(Get(new, "O"), 10)
    expect_equal(Get(new, "L"), 10)           # source "Default value": follows O, whatever the value in the table
    expect_equal(GetSource(new, "L"), "Default value")
    expect_equal(Get(cpd, "B"), 20)           # the existing compound follows the new global state
    expect_equal(GetSource(cpd, "B"), "Default value")
  })
})
