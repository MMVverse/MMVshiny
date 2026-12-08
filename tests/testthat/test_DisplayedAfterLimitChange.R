library(testthat)
library(shiny)
library(data.table)

test_that("the displayed value follows the value re-validated after a change of the limits (#40)", {
  spec <- rbind(
    mkInput("A", "A", "21"),
    mkInput("B", "B", "1", max = "shiny::reactive(state%>%Get('A') * 2)"),
    mkInput("K", "K", "1", max = "shiny::reactive(state%>%Get('A') * 2)", outofbounds = "keep with error")
  )
  testServer(function(input, output, session) {
    st <- InitState(spec, stateId = "stateLim", scriptsToSource = mkObservers(spec))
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
