#' Read input specification file and add columns with reactive expressions
#' for MIN, MAX, DEFAULT, MINNOTE, MAXNOTE and DEFNOTE.
#' 
#' The function looks for expressions of the form Get(something) and replaces 
#' them with state%>%Get('something'). 
#' The function also checks if all the IDs in the Get expressions are present in the 
#' ID column of the spec data table. If not, it stops execution and throws an error.
#'
#' Depending on the type of the ID, it then creates reactive expression columns in 
#' the spec data table. These reactive expressions are created by wrapping the expressions
#' in reactive({}) and assigning them to new columns in the spec data table. The names 
#' of these new columns are ExprVAL, ExprDEFNOTE, ExprMIN, ExprMINNOTE, ExprMAX, 
#' and ExprMAXNOTE.
#'
#' @param filename a character string indicating an xlsx file specifying input parameter
#' specification. It is expected that the sheet read contains at least the following columns:
#'  
#'   - ID: This column is used to identify each input parameter in the spec. 
#'   - TYPE: a character string column defining the type of the input. 
#'   - VALEXPR: This column is used in the creation of the ExprVAL reactive 
#' expression column. 
#'   - DEFAULTVALUENOTE: This column is used in the creation of the ExprDEFNOTE 
#' reactive expression column. It is passed to the ParseValExpr function. A note starting with
#' "WARN:" or "ERROR:" turns the status icon of a default value orange or red.
#'   - MIN: This column is used in the creation of the ExprMIN reactive expression 
#' column, but only for rows where the type is "numeric input". 
#'   - MINNOTE: This column is used in the creation of the ExprMINNOTE reactive 
#' expression column, but only for rows where the type is "numeric input". 
#'   - MAX: This column is used in the creation of the ExprMAX reactive expression 
#' column, but only for rows where the type is "numeric input". 
#'   - MAXNOTE: This column is used in the creation of the ExprMAXNOTE reactive 
#' expression column, but only for rows where the type is "numeric input". 
#'  
#' @param sheet the sheet of \code{filename} to read: a name or a position (default: the first sheet).
#' The global spec of an app with global inputs (see \code{\link{InitState}}) is typically stored in a
#' second sheet, e.g. \code{sheet = "Global"}.
#' @param globalSheet \code{NULL} (default) or the name or position of the sheet of \code{filename}
#' holding the global spec. Only needed if expressions of this spec use \code{GetGlobal(id)}: the
#' ids in these expressions are then checked against the ID column of that sheet.
#'
#' @section Expressions:
#' In the expression columns, \code{Get(id)} refers to the value of input \code{id} of the same state
#' and is replaced by \code{state\%>\%Get('id')}. \code{GetGlobal(id)} refers to the value of input
#' \code{id} of the global state passed as \code{globalState} to \code{\link{InitState}} and is replaced by
#' \code{globalState\%>\%Get('id')}. A global spec cannot use \code{GetGlobal()}. Specs not using
#' \code{GetGlobal()} are processed exactly as before.
#'
#' @return a data.table representing the input specification data with added columns
#' ExprVAL, ExprDEFNOTE, ExprMIN, ExprMINNOTE, ExprMAX, and ExprMAXNOTE. An
#' error is thrown if some of the IDs are duplicated. 
#' @importFrom readxl read_excel
#' @importFrom data.table as.data.table 
#' @importFrom data.table setkey
#' @importFrom data.table is.data.table
#' @importFrom shiny reactive
#' @importFrom shiny reactiveVal
#' @importFrom shiny reactiveValues
#' @export  
LoadStateSpecification <- function(filename, sheet = 1L, globalSheet = NULL) {
  spec <- as.data.table(read_excel(filename, sheet = sheet))
  spec <- normalize_newlines(spec)

  # IDs of the global spec, against which GetGlobal(id) expressions are checked
  globalIds <- NULL
  if(!is.null(globalSheet)) {
    globalIds <- as.data.table(read_excel(filename, sheet = globalSheet))$ID
  }
  
  # Replace 'Get(' with 'state%>%Get(' in R-code columns of spec
  # @param x is a character string representing the column text value to be parsed 
  # (if it is interpreted as a character string it must be valid R literal or NA_character_ or NA or empty string '').
  # @param idType is a character string representing the type of the ID column in the spec data table.
  # @param colType is a character string representing the type of the column in the spec data table - can be one of note, value, or action.
  # @return a character string representing a valid R expression that can be evaluated using \code{eval(parse(text = value))}.
  ParseValExpr <- function(x, idType, colType) {

    # GetGlobal(id): reference to an input of the global state
    gid <- unique(gsub("GetGlobal\\(([^\\)]+)\\)", "\\1",
                       unlist(regmatches(x, gregexpr("GetGlobal\\(([^\\)]+)\\)", x)))))
    if(length(gid) > 0) {
      if(is.null(globalIds)) {
        stop("ParseValExpr: GetGlobal() is used in the state-specification, but no globalSheet was given to ",
             "LoadStateSpecification() (or this is a global spec, which cannot use GetGlobal()): ", paste(gid, collapse = ", "))
      }
      if(!isTRUE(all(gid %in% globalIds))) {
        stop("ParseValExpr: Problem in state-specification - some of the id's in GetGlobal-expressions were not matched ",
             "against the ID column of the global spec: ", gid[!gid %in% globalIds])
      }
    }

    id <- gregexpr("Get\\(([^\\)]+)\\)", x)
    id <- unlist(regmatches(x, id))
    id <- gsub("Get\\(([^\\)]+)\\)", "\\1", id)
    id <- unique(id)
    if(!isTRUE(all(id %in% spec$ID))) {
      stop("ParseValExpr: Problem in state-specification - some of the id's in Get-expressions were not matched against ID column: ", 
           id[!id %in% spec$ID] )
    }
    x2 <- gsub("Get\\(([^\\)]+)\\)", "state%>%Get('\\1')", x)
    if(is.na(x2) || x2 == "") {
      if(colType == "value") {
        if(idType %in% c("numeric input", "numeric constant")) {
          "NA_real_"
        } else {
          "NA_character_"
        }
      } else if(colType == "action") {
        "NULL"
      } else if(colType == "note") {
        "NA_character_"
      } else {
        stop("ParseValExpr: colType should be one of 'value', 'note', or 'action'.")
      }
    } else {
      # GetGlobal(id) -> globalState%>%Get('id') (after the Get() replacement, which would otherwise match it)
      gsub("GetGlobal\\(([^\\)]+)\\)", "globalState%>%Get('\\1')", x2)
    }
  }
  
  # Create reactive expression columns for R-code columns in spec
  for(id in spec$ID) {
    type <- GetType(id = id, spec = spec)
    
    spec[ID == id, ExprVAL     := ParseValExpr(VALEXPR, idType = type, colType = "value")]
    spec[ID == id, ExprDEFNOTE := ParseValExpr(DEFAULTVALUENOTE, idType = type, colType = "note")]
    spec[ID == id, ExprMIN     := ParseValExpr(MIN, idType = type, colType = "value")]
    spec[ID == id, ExprMINNOTE := ParseValExpr(MINNOTE, idType = type, colType = "note")]
    spec[ID == id, ExprMAX     := ParseValExpr(MAX, idType = type, colType = "value")]
    spec[ID == id, ExprMAXNOTE := ParseValExpr(MAXNOTE, idType = type, colType = "note")]
    
    if("ACTIONEXPR" %in% names(spec)) {
      spec[ID == id, ExprACTION := ParseValExpr(ACTIONEXPR, idType = type, colType = "action")]
    } else {
      spec[ID == id, ExprACTION := "NULL"]
    }
  }
  
  spec
}

# Does any expression column of the spec refer to the global state (GetGlobal())?
SpecUsesGlobalState <- function(spec) {
  exprCols <- intersect(c("ExprVAL", "ExprDEFNOTE", "ExprMIN", "ExprMINNOTE", "ExprMAX", "ExprMAXNOTE", "ExprACTION"),
                        names(spec))
  length(exprCols) > 0 && any(vapply(exprCols, function(col) {
    any(grepl("globalState%>%", as.character(spec[[col]]), fixed = TRUE))
  }, logical(1)))
}

# Create an environment to store the state id counter used to generate unique prefixGuiIds
prefixEnv <- new.env()
prefixEnv$counter <- 0

#' Generate next unique prefix for GUI parameter inputs
#' @return a character string representing the next unique prefix for GUI parameter inputs 
#' in the formate stateX where X is a number.
#' @export
NextStateId <- function() {
  prefixEnv$counter <- prefixEnv$counter + 1
  pref <- paste0("state", prefixEnv$counter)
  cat2("== NextStateId ==: ", pref, "\n")
  pref
}

#' Initialize state object based on a parameter specification
#' @param spec a data.table denoting the parameter specification.
#' @param stateId a character string to be used as an identifier of this state object in lists of states.
#' If this is set to "<auto>" (default), the id will be set to "stateX" where X is a unique number 
#' for the duration of the session. Unless listObjects defines a prefixGuiId element, the stateId will
#' be used as a prefix of GUI inputs for all parameters in the state (see also \code{\link{GetGuiId}}).
#' @param listObjects a named list of objects to be added to the state environment. No checks are done for conflicts
#' with the names created in the state during initialization (see the full list in the Value section).
#' @param scriptsToSource a character vector of script file paths to source in the state environment.
#' @param seed \code{FALSE} (default), \code{TRUE} or a snapshot from \code{\link{BuildStateSnapshot}}.
#' See the section "Seeded states".
#' @param globalState \code{NULL} (default) or a state created by \code{InitState()} from a global spec. See the
#' section "Global state".
#'
#' @section Global state:
#' Inputs that are not specific to a compound or scenario (e.g. a coverage period or a number of doses
#' shared by all compounds) can be specified in a separate spec, the global spec (typically a second sheet
#' of the spec workbook, \code{LoadStateSpecification(filename, sheet = "Global")}), and handled by a
#' state of their own, created once per session with \code{InitState(globalSpec, stateId = ...)}. That
#' global state works like any other state: default expressions, MIN and MAX, source, reset, info icon,
#' generated observers, \code{\link{SetReportInput}}, \code{\link{SetReportInputs}}.
#'
#' Ordinary states created with \code{globalState = <the global state>} can refer to the inputs of
#' the global state with \code{GetGlobal(id)} in the expressions of their spec (VALEXPR, DEFAULTVALUENOTE,
#' MIN, MINNOTE, MAX, MAXNOTE; see \code{\link{LoadStateSpecification}}) and, as \code{globalState}, in the
#' \code{scriptsToSource}. The expressions are reactive, so a default, a limit or a note follows the global
#' input. It is an error to create a state from a spec using \code{GetGlobal()} without \code{globalState}.
#' With \code{seed = TRUE} the snapshot is built against the given global state and cached per set of
#' global values (see \code{\link{BuildStateSnapshot}}), so seeding works for such states too.
#'
#' @section Seeded states:
#' With \code{seed = TRUE} the new state is not initialised by running the reset, default, min and
#' max observers of every input once: the settled result of that computation, built once per R
#' process by \code{\link{BuildStateSnapshot}} for the same \code{spec}, \code{listObjects} and
#' \code{scriptsToSource}, is written into the state before \code{scriptsToSource} are sourced, and
#' \code{state$seeded} is set to \code{TRUE}. If no snapshot can be built, the state is
#' initialised the live way. The snapshot is also cached on disk, so it survives restarts of the
#' R process - see \code{\link{BuildStateSnapshot}}.
#'
#' The default, min and max observers must be generated with
#' \code{\link{GenerateScriptCreatingObservers}(seedable = TRUE)}. In a seeded state each of them
#' skips the body of its first run - and only that - if neither its event value nor the validated
#' value, source and event of its input changed since seeding. Otherwise the body runs as usual:
#' the state can be changed between \code{InitState()} and the first reactive flush (e.g. when an
#' uploaded Science Cloud file or report is applied), and the first run is then needed to process
#' that change. Reset observers need no guard, since the seeded event is already cleared. The
#' check is made by \code{\link{SkipSeededRun}}, which generated code calls.
#' 
#' @return an initialized state environment containing the following objects (created in this order):
#' * MYSTATE: A reference to the state object itself
#' * stateId: The stateId argument or automatically generated unique identifier if "<auto>" was passed as the stateId.
#' * spec: The spec argument
#' * status: A reactiveValues object containing the status of each input parameter
#' * statusIconClass: A reactiveValues object containing the icon class for the status of each input parameter
#' * statusIconColor: A reactiveValues object containing the icon color for the status of each input parameter
#' * statusTitle: A reactiveValues object containing the title for the status of each input parameter
#' * statusText: A reactiveValues object containing the text for the status of each input parameter
#' * event: A reactiveValues object containing the latest event for each input parameter
#' * validated: A reactiveValues object containing the validated value for each input parameter
#' * displayed: A reactiveValues object containing the displayed value for each input parameter
#' * resetCount: A reactiveValues object containing the reset count for each input parameter - this 
#' is incremented when the Reset button is pressed to trigger observers.
#' * guiInput: A reactiveValues object containing the value inputted by the user in the gui input field 
#' for each input parameter
#' * reportInput: A reactiveValues object containing the value read from the Basic Inputs or Advanced Inputs 
#' tab of a MMVSola report for each input parameter
#' * scInput: A reactiveValues object containing the average value from the included records matching the SCFILTER column
#' of each input parameter
#' * scRawData: A reactiveVal object containing an inputted Science Cloud extract set by SetSCRawData
#' * scRawDataChanged: A reactiveVal object containing a flag to indicate that the SC data has changed
#' * default: A list object containing the default value or parsed expression for each input parameter read from the VALEXPR column
#' of spec
#' * defaultNote: A list object containing the default value note or parsed expression for each input parameter read from the 
#' DEFAULTVALUENOTE column of spec
#' * min: A list object containing the min value or parsed expression for each numeric input parameter read from the MIN column of spec
#' * minNote: A list object containing the min value note or parsed expression for each numeric input parameter read from the MINNOTE 
#' column of spec
#' * max: A list object containing the max value or parsed expression for each numeric input parameter read from the MAX column of spec
#' * maxNote: A list object containing the max value note or parsed expression for each numeric input parameter read from the MAXNOTE 
#' column of spec
#' * seeded: \code{TRUE} if the state was seeded from a snapshot, otherwise \code{FALSE}.
#' * objects created from the listObjects argument
#' * objects created from sourcing the R scripts in the scriptsToSource argument
#' 
#' @param FLAG_ignoreNameConflicts logical; if `TRUE`, skip the check for name conflicts between
#'   listObjects and the names created internally during state initialization.
#' @importFrom R.utils System
#' @export
#' @md
InitState <- function(spec, stateId = "<auto>", listObjects = NULL, FLAG_ignoreNameConflicts = FALSE, scriptsToSource = NULL,
                      seed = FALSE, globalState = NULL) {
  spec <- as.data.table(spec) 
  setkey(spec, ID)

  if(is.null(globalState) && SpecUsesGlobalState(spec)) {
    stop("InitState: the spec uses GetGlobal() in its expressions, but no globalState was passed.")
  }
  
  tStart1 <- R.utils::System$currentTimeMillis()
  state <- new.env()
  
  # Like 'this' in java and C++
  state$MYSTATE <- state
  
  state$stateId <- as.character(stateId)
  if(state$stateId == "<auto>") {
    state$stateId <- NextStateId()
  }

  # The global state (or NULL), also the object the expressions of GetGlobal() refer to
  state$globalState <- globalState
  
  with(state, {
    # Input specification
    spec = spec 
    
    # status object for each input, containing information about source, value within limits, value replaced during validation, etc.
    status = reactiveValues() 
    
    statusIconClass = reactiveValues()
    statusIconColor = reactiveValues()
    statusTitle = reactiveValues()
    statusText = reactiveValues()
    
    # latest input event triggering input processing: one of "INIT","USER","REPORT"
    event = reactiveValues()
    
    # value used for all calculations
    validated = reactiveValues()
    
    # value displayed in the gui input field - can be a rounded version of validated
    displayed = reactiveValues()
    
    # integer incremented for each input field, when the Reset button is pressed
    resetCount = reactiveValues()
    
    # value inputted by the user in the gui input field
    guiInput = reactiveValues()
    
    # value read from the Basic Inputs or Advanced Inputs tab of a MMVSola report
    reportInput = reactiveValues()
    
    # average value from the included records corresponding to a parameter in a Science Cloud input file
    scInput = reactiveValues()
    
    # action handlers for action button inputs (plain list of NULLs or functions, not reactive)
    actionHandler = list()
    
    # Science Cloud input ile
    # - NULL: no Science Cloud file uploaded
    # - data.table: Uploaded Science Cloud file limited to the data for the first compound in it and 
    # augmented with columns INCLUDE (TRUE/FALSE), `REASON TO EXCLUDE` (text), ID (ID of affected parameters), 
    # and `PARAMETERS AFFECTED`
    scRawData = reactiveVal()
    scRawDataChanged = reactiveVal(1)
    
    # lists of numeric or character values or reactive expressions as per specification
    default = list()
    defaultNote = list()
    min = list()
    minNote = list()
    max = list()
    maxNote = list()
  })
  
  # Add objects from the listObjects argument
  if(!is.null(listObjects)) {
    for(name in names(listObjects)) {
      state[[name]] <- listObjects[[name]]
    }
  }
  
  
  tEnd1 <- R.utils::System$currentTimeMillis()
  
  cat("Creating state list object: ", tEnd1-tStart1, " ms\n")
  
  # Create state objects
  tStart3 <- R.utils::System$currentTimeMillis()
  for(id in spec$ID) {
    type <- GetType(id = id, spec = spec)
    if(type %in% c("numeric input", "text input", "radio input", "select input", "checkbox input")) {
      state$event[[id]] <- "INIT"

      exprs <- spec[.(id), .(ExprVAL, ExprDEFNOTE, ExprMIN, ExprMINNOTE, ExprMAX, ExprMAXNOTE), on = "ID"]
      state$default[[id]] <- eval(parse(text = exprs$ExprVAL))
      state$defaultNote[[id]] <- eval(parse(text = exprs$ExprDEFNOTE))
      state$min[[id]] <- eval(parse(text = exprs$ExprMIN))
      state$minNote[[id]] <- eval(parse(text = exprs$ExprMINNOTE))
      state$max[[id]] <- eval(parse(text = exprs$ExprMAX))
      state$maxNote[[id]] <- eval(parse(text = exprs$ExprMAXNOTE))

      state$validated[[id]] <- NAVal(id = id, spec = spec, type = type)
      state$displayed[[id]] <- NAVal(id = id, spec = spec, type = type)

      state$resetCount[[id]] <- 0

      state$guiInput[[id]] <- NAVal(id = id, spec = spec, type = type)
      state$reportInput[[id]] <- NAVal(id = id, spec = spec, type = type)
      state$scInput[[id]] <- NAVal(id = id, spec = spec, type = type)


      state$status[[id]] <- list(
        source = "Default value",
        valid = "OK",
        note = GetValidationNote(id = id, spec = spec)
      )

      state$statusIconClass[[id]] <- "glyphicon glyphicon-info-sign"
      state$statusIconColor[[id]] <- "#337ab7"
      state$statusTitle[[id]] <- "Info"
      state$statusText[[id]] <- GetValidationNote(id = id, spec = spec)
    } else if(type %in% c("numeric constant")) {
      defVal <- try(as.numeric(eval(parse(text=as.character(spec[.(id), VALEXPR, on = "ID"])))), silent = TRUE)
      if(is.null(defVal) || !is.numeric(defVal) || is.na(defVal)) {
        stop("InitState: VALEXPR could not be evaluated as a numeric for numeric constant ",id)
      } else {
        state$validated[[id]] <- defVal
      }
    } else if(type == "action button input") {
      state$actionHandler[[id]] <- eval(parse(text = spec[.(id), ExprACTION, on = "ID"]))
    } else if(type == "reactive") {
      state$default[[id]] <- eval(parse(text = spec[.(id), ExprVAL, on = "ID"]))
    }
  }
  tEnd3 <- R.utils::System$currentTimeMillis()
  cat("Create state objects: ", tEnd3-tStart3, " ms\n")
  
  # Seed the state from the cached snapshot before any observers exist.
  state$seeded <- FALSE
  state$seedConsumed <- new.env()
  if(!isFALSE(seed)) {
    snapshot <- if(inherits(seed, "MMVshinyStateSnapshot")) {
      seed
    } else {
      BuildStateSnapshot(spec, listObjects = listObjects, scriptsToSource = scriptsToSource,
                         globalState = globalState)
    }
    if(!is.null(snapshot) && setequal(names(snapshot$validated), shiny::isolate(names(state$event)))) {
      SeedState(state, snapshot)
      state$seedSnapshot <- snapshot
      state$seeded <- TRUE
    }
  }
  
  # Source the scripts in the state environment
  if(is.character(scriptsToSource) && length(scriptsToSource) > 0) {
    for(script in scriptsToSource) {
      if(file.exists(script)) {
        source(script, local = state)
      } else {
        stop("InitState: Script file ", script, " does not exist.")
      }
    }
  }
  
  state
}

#' Get the state identifier for a state object
#' @param state a state object.
#' @return a character string representing the state identifier - this is the stateId argument passed to InitState, 
#' or a unique identifier generated by NextStateId if "<auto>" was passed as the stateId argument.
#' @export
GetStateId <- function(state) {
  state$stateId
}

#' Update the state when the user changes the value in a GUI input field
#' @param s the state object
#' @param input the shiny input object.
#' @param id the ID of the input field
#' @param inputValue the value of the input field. If this parameter is left missing, 
#' the value of the input field is read from the shiny input object. Otherwise, the
#' value of the input field from the shiny input object is ignored and this value is
#' used instead.
#' @param output the shiny output object - this is passed to the handler of action button 
#' inputs, but is not used for other input types.
#' @param session the shiny session object - this is passed to the handler of action button 
#' inputs, but is not used for other input types.
#' @return the validated input value based on the user input
#' @export
ProcessGuiInputEvent <- function(s, input, id, inputValue, output = NULL, session = getDefaultReactiveDomain()) {
  if(missing(inputValue)) {
    inputValue <- input[[GetGuiId(s,id)]]
  }
  
  # Action buttons are handled via a countID trigger; they do not participate in validation/displayed.
  if(s %>% GetType(id) == "action button input") {
    handler <- s$actionHandler[[id]]
    if(is.null(handler)) {
      return(s)
    }
    if(!is.function(handler)) {
      stop("ACTIONEXPR for id=", id, " must evaluate to a function(state, input, output, session).")
    }
    handler(state = s, input = input, output = output, session = session)
    return(s)
  }

  if( (s%>%GetType(id) == "numeric input" && length(inputValue) > 0 && !identical(as.numeric(s%>%GetDisplayed(id)), as.numeric(inputValue)) ) ||
      (s%>%GetType(id) == "text input" && length(inputValue) > 0 && !identical(as.character(s%>%GetDisplayed(id)), as.character(inputValue)) ) ||
      (s%>%GetType(id) %in% c("radio input", "select input") && length(inputValue) > 0 && !identical(as.character(s%>%GetDisplayed(id)), as.character(inputValue)) ) ||
      (s%>%GetType(id) == "checkbox input" && length(inputValue) > 0 && !identical(isTRUE(s%>%GetDisplayed(id)), isTRUE(inputValue)) ) ) {
    
    # The user has changed the value in the GUI input field
    cat2('3.')
    
    s%>%SetEvent(id, "USER")
    
    s%>%SetGuiInput(id, inputValue)
    validated <- s%>%Validate(id, "USER")
    s%>%SetDisplayed(id, validated)
    s%>%SetInfoIcon(id)
    s%>%SetEvent(id, NA_character_)
    
    
    cat2("_",id, sep = "")
    
    validated
  } 
}

#' Re-initialize an input after the user has invoked reset for the state object to which it belongs
#' @param s the state object
#' @param id the ID of the input field
#' @return the validated re-initialized value for the input
#' 
#' @details
#' This function is supposed to be called from an observer of GetResetCount(s, id). 
#' Calling this function will re-initialize the input field to its default value and update its 
#' displayed value, color and info icon.
#' 
#' @export
ProcessResetEvent <- function(s, id) {
  if( isTRUE(s%>%GetEvent(id) == "INIT") ) {
    # Initialization or the user has pressed the Reset button and SetGuiInput and SetReportInput have been called with NA vales
    cat2('5.')
    # Re-initialize everything
    validated <- s%>%Validate(id, "INIT")
    s%>%SetDisplayed(id, validated)
    s%>%SetInfoIcon(id)
    s%>%SetEvent(id, NA_character_)
    
    cat2("_",id, sep = "")
    
    validated
  }
}

#' Validate a new SC input value, update the displayed value and the info icon
#' 
#' @param s the state object.
#' @param id the ID of the input parameter.
#' 
#' @details
#' This function is supposed to be called from an observer of GetSCInput(s, id). 
#' The call to this function will not do anything if not \code{isTRUE(GetEvent(s, id) == "SCDATA")}.
#' This function is not supposed to be called by users, but by automatically generated reactive observers.
#' 
#' @seealso \code{\link{SetSCInput}}, \code{\link{GenerateScriptCreatingObservers}}
#' 
#' @return the validated value for the input. 
#' @export
ProcessSCInputEvent <- function(s, id) {
  if( isTRUE(s%>%GetEvent(id) == "SCDATA") ) {
    # The user has uploaded a Science Cloud file and SetSCInput(id, ...) has been called
    cat2('6.', id, sep = "")
    
    validated <- s%>%Validate(id, "SCDATA")
    s%>%SetDisplayed(id, validated)
    s%>%SetInfoIcon(id)
    s%>%SetEvent(id, NA_character_)
    
    cat2("_",validated, sep = "")
    
    validated
  } 
}

#' Validate an input value read from a report, update the displayed value and the 
#' info icon
#' 
#' @param s the state object.
#' @param id the ID of the input parameter.
#' 
#' @details
#' Calling this function will not do anything if not \code{isTRUE(GetEvent(s, id) == "REPORT")}.
#' This function is not supposed to be called by users, but by automatically generated reactive observers.
#' 
#' @seealso \code{\link{GenerateScriptCreatingObservers}}
#' @return the validated input value or nothing if not 
#' \code{isTRUE(GetEvent(s, id) == "REPORT")}.
#' @export
ProcessReportInputEvent <- function(s, id) {
  
  if( isTRUE(s%>%GetEvent(id) == "REPORT") ) {
    
    # The user has uploaded a report and SetReportInput(id, ...) has been called
    cat2('7.')
    validated <- s%>%Validate(id, "REPORT")
    s%>%SetDisplayed(id, validated)
    s%>%SetInfoIcon(id)
    s%>%SetEvent(id, NA_character_)
    
    cat2("_",id, sep = "")
    
    validated
  } 
}

#' Validate default input value after it has changed
#' 
#' @param s the state object.
#' @param id the ID of the input parameter.
#' 
#' @details
#' This function is supposed to be called from an observer of GetDefault(s, id).
#' The call to this function will not do anything if not 
#' \code{is.na(s%>%GetEvent(id)) && s%>%GetSource(id) == "Default value"}.
#' 
#' @return the validated value for the input or nothing if not
#'  \code{is.na(s%>%GetEvent(id)) && s%>%GetSource(id) == "Default value"}.
#' @export
ProcessDefaultChangedEvent <- function(s, id) {
  if( is.na(s%>%GetEvent(id)) ) {
    
    # Reactive expression probably triggerred by gui or report input to another input field, on which this one's 
    # default value depends.
    cat2('4.',id, sep = "")
    
    source <- s%>%GetSource(id)
    cat2('source:', source, '; ')
    
    if(source == "Default value") {
      
      cat2('1.')
      
      s%>%SetEvent(id, "DEFAULT")
      validated <- s%>%Validate(id, "DEFAULT")
      s%>%SetDisplayed(id, validated)
      s%>%SetInfoIcon(id)
      s%>%SetEvent(id, NA_character_)
      
      cat2(', validated:', validated, sep = "")
      
      validated
    }
  } 
}

# After a change of the limits the validated value can differ from what the GUI field shows
# (e.g. clamped to the new MAX): update the displayed value, so that the field and the model agree
# (and a user entry equal to the stale displayed value is not ignored by ProcessGuiInputEvent()).
RefreshDisplayedIfChanged <- function(s, id, validated) {
  type <- GetType(s, id)
  shown <- shiny::isolate(GetDisplayed(s, id))
  v <- validated
  attributes(v) <- NULL
  if(type == "numeric input") {
    v <- round(v, GetDecDigits(s, id))
  }
  if(length(shown) == 0 || !identical(as.vector(shown), as.vector(v))) {
    SetDisplayed(s, id, validated)
  }
  invisible(NULL)
}

#' Validate the current value of an input parameter after its MIN has changed and
#' update the info icon
#' 
#' @param s the state object.
#' @param id the ID of the input parameter.
#' 
#' @details
#' This function is supposed to be called from an observer of GetMin(s, id). The 
#' MIN value for an input parameter can changed if it is dependent on another input.
#' 
#' @return the validated value for the input.
#' @export
ProcessMinChangedEvent <- function(s, id) {
  # Reactive expression probably triggerred by gui or report input to another input field, on which this one's 
  # default value depends.
  cat2('8.')
  
  currentEvent <- s%>%GetEvent(id) 
  
  s%>%SetEvent(id, "MIN")
  validated <- s%>%Validate(id, "MIN")
  s%>%RefreshDisplayedIfChanged(id, validated)
  s%>%SetInfoIcon(id)
  s%>%SetEvent(id, currentEvent)
  
  cat2("_",id, sep = "")
  
  validated
}
#' Validate the current value of an input parameter after its MAX has changed and
#' update the info icon
#' 
#' @param s the state object.
#' @param id the ID of the input parameter.
#' 
#' @details
#' This function is supposed to be called from an observer of GetMax(s, id). The 
#' MAX value for an input parameter can changed if it is dependent on another input.
#' 
#' @return the validated value for the input.
#' @export
ProcessMaxChangedEvent <- function(s, id) {
  # Reactive expression probably triggerred by gui or report input to another input field, on which this one's 
  # default value depends.
  cat2('9.')
  
  # Keep memo of the current event (it has happened to be REPORT and we don't want to lose it).
  currentEvent <- s%>%GetEvent(id)
  s%>%SetEvent(id, "MAX")
  validated <- s%>%Validate(id, "MAX")
  s%>%RefreshDisplayedIfChanged(id, validated)
  s%>%SetInfoIcon(id)
  # Restore the current event
  s%>%SetEvent(id, currentEvent)
  
  cat2("_",id, sep = "")
  
  validated
}

#' Update the value of a GUI input field following a change in the corresponding displayed reactive value in a state object
#' @param s the state object.
#' @param id the ID of the input field and input parameter.
#' @return nothing - this function only has side effects.
#' @export
ProcessDisplayedChangedEvent <- function(s, id) {
  cat2('10.')
  
  cat2("_",id, sep = "")
  
  # Keep memo of the current event.
  currentEvent <- s%>%GetEvent(id)
  s%>%SetEvent(id, "DISPLAYED")
  
  s%>%PushDisplayed(id)
  
  # Restore the current event
  s%>%SetEvent(id, currentEvent)
}

# Push the displayed value and the colour of an input to the browser (js$backgroundCol(), js$fontCol()
# and the update*Input() function for the type of id). The colours depend on the source of the
# value (options MMVshiny.source2FontColour and MMVshiny.source2BackgroundColour).
# Called from ProcessDisplayedChangedEvent() (observer based) and, if synchronous = TRUE, from
# SetDisplayed().
PushDisplayed <- function(s, id) {
  source2FontColour <- getOption("MMVshiny.source2FontColour", 
                                 default = c(`Default value` = "black",
                                             `User input` = "black",
                                             `Science Cloud` = "black"))
  
  source2BackgroundColour <- getOption("MMVshiny.source2BackgroundColour", 
                                       default = c(`Default value` = "azure",
                                                   `User input` = "white",
                                                   `Science Cloud` = "ivory"))
  
  # isolate: PushDisplayed() can be called from SetDisplayed() in any context
  shiny::isolate({
    source <- GetSource(s, id)
    type <- GetType(s, id)
    displayed <- GetDisplayed(s, id)
  })
  
  js$backgroundCol(GetGuiId(s, id), unname(source2BackgroundColour[source]))
  js$fontCol(GetGuiId(s, id), unname(source2FontColour[source]))
  
  if(type == "numeric input") {
    UpdateNumericInput(inputId = GetGuiId(s, id), value = displayed)
  } else if(type == "text input") {
    UpdateTextInput(inputId = GetGuiId(s, id), value = displayed)
  } else if(type == "radio input") {
    UpdateRadioButtons(inputId = GetGuiId(s, id), selected = displayed)
  } else if(type == "select input") {
    UpdateSelectInput(inputId = GetGuiId(s, id), selected = displayed)
  } else if(type == "checkbox input") {
    UpdateCheckboxInput(inputId = GetGuiId(s, id), value = isTRUE(displayed))
  }
  invisible(NULL)
}



#' Reinitialize a state object
#' @param state the state object.
#' @return nothing - calling this function only has side effects.
#' @importFrom shinyjs enable
#' @export
Reset <- function(state) {
  cat("\n\n==================================\n==================RESET=================\n\n")
  
  shinyjs::enable("file1")
  
  for(id in state$spec$ID) {
    
    if(GetType(state, id) %in% c("numeric input", "text input", "radio input", "select input", "checkbox input")) {
      SetEvent(state, id, "INIT")
      SetSCInput(state, id, NAVal(state, id = id))
      SetReportInput(state, id, NAVal(state, id = id))
      SetGuiInput(state, id, NAVal(state, id = id))
    } 
    
  }
  
  for(id in state$spec$ID) {
    
    if(GetType(state, id) %in% c("numeric input", "text input", "radio input", "select input", "checkbox input")) {
      IncrementResetCount(state, id)
    }
  }
  
  SetSCRawData(state, NULL)
}

#' Get validated value stripped of attributes for id in a state object
#' @param state a state object.
#' @param id a character string id.
#' @return the currently validated value for id in state.
#' @export
Get <- function(state, id) {
  #cat("Get(",id,")")
  type <- GetType(state, id)
  if(type %in% c("numeric input", "numeric constant", "text input", "radio input", "select input", "checkbox input")) {
    validated <- state%>%GetValidated(id)
    attributes(validated) <- NULL
    validated
  } else if(type == "reactive") {
    state%>%GetDefault(id)
  }
}

#' Get validation note for validated value for id in a state object
#' @param state a state object.
#' @param id a character string id.
#' @param spec the parameter specification table. Default: `state$spec`.
#' @return a character vector.
#' @export
GetValidationNote <- function(state, id, spec = state$spec) {
  if(!missing(state)) {
    status <- state%>%GetStatus(id)
    note <- status$validationNote
  } else {
    note <- NULL
  }
  
  note
}

#' Get source for validated value for id in a state object
#' @param state a state object.
#' @param id a character string id.
#' @return a character string: For inputs, one of "User input", "Report input", "Default value"; 
#' For numeric constants the value for id in the SOURCE column of state$spec.
#' @export
GetSource <- function(state, id) {
  if(GetType(state, id) %in% c("numeric input", "text input", "radio input", "select input", "checkbox input")) {
    status <- GetStatus(state, id)
    status$source
  } else {
    state$spec[.(id), SOURCE, on = "ID"]
  }
}

#' Get the type of a parameter in a state object
#' @param state the state object
#' @param id the id of the parameter
#' @param spec the parameter specification table. Default: `state$spec`. This argument
#' only needs to be specified if calling outside of a reactive context without 
#' initialized state.
#'
#' Supported parameter types are "text input", "numeric input", "radio input", "numeric constant"
#'
#' @return the TYPE column value for id in the parameter spec
#' @export
GetType <- function(state, id, spec=state$spec) {
  spec[.(id), TYPE, on = "ID"]
}

#' Get the unit of a parameter in a state object
#' @param state the state object
#' @param id the id of the parameter
#' @param spec the parameter specification table. Default: `state$spec`. This argument
#' only needs to be specified if calling outside of a reactive context without 
#' initialized state.
#'
#' @return the UNIT column value for id in the parameter spec
#' @export
GetUnit <- function(state, id, spec = state$spec) {
  spec[.(id), UNIT, on = "ID"]
}

#' Get the out-of-bound policy for a numeric input id in a state object
#' @param state a state object
#' @param id the id of a numeric input parameter.
#' @return a character string, one of "nearest", or "na", or NA_character_ if id is not a 
#' numeric input.
#' @export
GetOutOfBounds <- function(state, id) {
  if(GetType(state, id) %in% c("numeric input")) {
    res <- tolower(state$spec[.(id), OUTOFBOUNDS, on = "ID"])
    if(!res %in% c("na", "nearest", "default or nearest", "keep with error")) {
      stop("In parameter spec OUTOFBOUNDS for numeric input ",id," should be either 'na', 'nearest', 'default or nearest', or 'keep with error'.")
    } 
    res
  } else {
    NA_character_
  } 
}

#' Get the min value for a numeric input id in a state
#' @param state a state object
#' @param id the id of a numeric input parameter.
#' @param spec the parameter specification table. Default: `state$spec`. 
#' @return if id is a numeric input, the value of the MIN expression for it, otherwise an error is thrown.
#' @export
GetMin <- function(state, id, spec = state$spec) {
  if(GetType(id = id, spec = spec) %in% c("numeric input")) {
    if(!missing(state)) {
      if(is.function(state$min[[id]])) {
        as.numeric(state$min[[id]]())
      } else {
        as.numeric(state$min[[id]])
      }
    } else {
      res <- try(as.numeric(spec[.(id), MIN, on = "ID"]), silent = TRUE)
      if(is.numeric(res)) {
        res
      } else {
        NA_real_
      }
    }
  } else {
    stop("GetMin called on non-numeric input ",id)
  }
}

#' Get the reactive note associated with the min value of a numeric input in a state
#' @param state a state object
#' @param id the id of a numeric input parameter.
#' @param spec the parameter specification table. Default: `state$spec`.
#' @return if id is a numeric input, the value of the MINNOTE expression for it, otherwise NA.
#' @export
GetMinNote <- function(state, id, spec = state$spec) {
  if(GetType(id = id, spec = spec) == "numeric input") {
    if(!missing(state)) {
      if(is.function(state$minNote[[id]])) {
        as.character(state$minNote[[id]]())
      } else {
        as.character(state$minNote[[id]])
      }
    } else {
      res <- try(as.character(spec[.(id), MINNOTE, on = "ID"]), silent = TRUE)
      if(is.character(res)) {
        res
      } else {
        NA_character_
      }
    }
  } else {
    NA_character_
  }
}


#' Get the max value for a numeric input id in a state
#' @param state a state object
#' @param id the id of a numeric input parameter.
#' @param spec the parameter specification table. Default: `state$spec`.
#' @return if id is a numeric input, the value of the MAX expression for it, otherwise an error is thrown.
#' @export
GetMax <- function(state, id, spec = state$spec) {
  if(GetType(id = id, spec = spec) %in% c("numeric input")) {
    if(!missing(state)) {
      if(is.function(state$max[[id]])) {
        as.numeric(state$max[[id]]())
      } else {
        as.numeric(state$max[[id]])
      }
    } else {
      res <- try(as.numeric(spec[.(id), MAX, on = "ID"]), silent = TRUE)
      if(is.numeric(res)) {
        res
      } else {
        NA_real_
      }
    }
  } else {
    stop("GetMax called on non-numeric input ",id)
  }
}

#' Get the reactive note associated with the max value of a numeric input in a state
#' @param state a state object
#' @param id the id of a numeric input parameter.
#' @param spec the parameter specification table. Default: `state$spec`.
#' @return if id is a numeric input, the value of the MAXNOTE expression for it, otherwise NA.
#' @export
GetMaxNote <- function(state, id, spec = state$spec) {
  if(GetType(id = id, spec = spec) == "numeric input") {
    if(!missing(state)) {
      if(is.function(state$maxNote[[id]])) {
        as.character(state$maxNote[[id]]())
      } else {
        as.character(state$maxNote[[id]])
      }
    } else {
      res <- try(as.character(spec[.(id), MAXNOTE, on = "ID"]), silent = TRUE)
      if(is.character(res)) {
        res
      } else {
        NA_character_
      }
    }
  } else {
    NA_character_
  }
}

#' For a numeric input, get the DECDIGITS value to use for rounding
#' @param state a state object
#' @param id the id of a numeric input parameter.
#' @param spec the parameter specification table. Default: `state$spec`.
#' @return if id is a numeric input, the value of the DECDIGITS column for it, otherwise NA.
#' @export
GetDecDigits <- function(state, id, spec = state$spec) {
  if(GetType(id = id, spec = spec) == "numeric input") {
    as.integer(spec[.(id), DECDIGITS, on = "ID"])
  } else {
    NA_integer_
  }
}

#' Set the validated state for input parameter id, based on the available report input, gui input, 
#' dependancy input values and default value
#' 
#' @param state the state object.
#' @param id id of the input parameter.
#' @param logMessage a character string used for debugging purpose only.
#' 
#' @return the validated value. This function has side effects on the state object - it updates
#' the validated value and the status for id.
#' @export
Validate <- function(state, id, logMessage) {
  cat2(" validate ")
  
  event <- state%>%GetEvent(id)
  status <- state%>%GetStatus(id)
  
  if(event == "USER") {
    if( is.na(state%>%GetGuiInput(id)) ) {
      cat2('1.')
      # The user has deleted the value in the gui input field => use default value
      validated <- ValidateValue(state, id, state%>%GetDefault(id))
      state%>%SetValidated(id, validated)
      state%>%SetStatus(id, source="Default value")
      validated
    } else {
      cat2('2.')
      # The user has changed the input value to a non-NA value
      validated <- ValidateValue(state, id, state%>%GetGuiInput(id))
      state%>%SetValidated(id, validated)
      state%>%SetStatus(id, source="User input")
      validated
    }
  } else if(event == "SCDATA") {
    cat2('3.')
    if(is.na(state%>%GetSCInput(id))) {
      cat2('1.')
      # The user has deleted unchecked all records in the Science Cloud data affecting this parameter => use default value
      validated <- ValidateValue(state, id, state%>%GetDefault(id))
      state%>%SetValidated(id, validated)
      state%>%SetStatus(id, source="Default value")
      validated
    } else {
      cat2('2.')
      # The user has uploaded a report in which the value for id is not NA
      validated <- ValidateValue(state, id, state%>%GetSCInput(id))
      state%>%SetValidated(id, validated)
      state%>%SetStatus(id, source="Science Cloud")
      validated
    }
  } else if(event == "REPORT") {
    cat2('4.')
    # The user has uploaded a report in which the value for id is not NA
    validated <- ValidateValue(state, id, state%>%GetReportInput(id))
    state%>%SetValidated(id, validated)
    state%>%SetStatus(id, source=status[["reportSource"]])
    validated
  } else if(event == "INIT") {
    cat2('5.')
    # Initialization with default value
    validated <- ValidateValue(state, id, state%>%GetDefault(id))
    state%>%SetValidated(id, validated)
    state%>%SetStatus(id, source="Default value")
    validated
  } else if(event == "DEFAULT") {
    cat2('6.')
    # Re-initialization after change in a dependancy
    validated <- ValidateValue(state, id, state%>%GetDefault(id))
    state%>%SetValidated(id, validated)
    state%>%SetStatus(id, source="Default value")
    validated
  } else if(event == "MIN") {
    cat2('7.')
    # Re-evaluate value within boundaries after MIN has changed as a result of a change to another parameter.
    validated <- ValidateValue(state, id, state%>%Get(id))
    state%>%SetValidated(id, validated)
    validated
  } else if(event == "MAX") {
    cat2('8.')
    # Re-evaluate value within boundaries after MAX has changed as a result of a change to another parameter.
    validated <- ValidateValue(state, id, state%>%Get(id))
    state%>%SetValidated(id, validated)
    validated
  } else {
    stop("Validate: unknown event", event, " for id=", id)
  }
  
}

#' Get the validated value for id given a suggested value, without updating
#' the validated state for id
#' @param state a state object.
#' @param id a character string id.
#' @param value the suggested value to validate.
#' @return the validated value corresponding to value
ValidateValue <- function(state, id, value) {
  if(GetType(state,id) %in% c("numeric input")) {
    validated <- state%>%ValidateBoundaries(id, value)
  } else if(GetType(state,id) == "text input") {
    validated <- state%>%ValidateText(id, value)
  } else if(GetType(state,id) %in% c("radio input", "select input")) {
    validated <- state%>%ValidateRadio(id, value)
  } else if(GetType(state,id) == "checkbox input") {
    validated <- isTRUE(value)
    state%>%SetStatus(id, validationNote = paste0("OK:", validated))
  }

  validated
}

#' Validate that a numeric input value is within `[min,max]` interval
#' @param state a state object
#' @param id the id of a numeric input parameter.  
#' @param value a numeric vector containing the input values to 
#' validate. Each value of this vector is checked to be within the interval 
#' `[GetMin(state, id),GetMax(state,id)]` and if it is outside the interval, 
#' this value is replaced depending on `GetOutOfBounds(state,id)`: if 'nearest', 
#' the nearest boudnary is used; if 'na', NA_real_ is used. 
#' The vector can be of length bigger than one, in particular, 
#' if the same numeric input is informed from a Science Cloud file. 
#' 
#' @return a numeric vector of the same length as `value`. As a side effect, SetStatus is called on id
#' with setting validationNote to a text string.
ValidateBoundaries <- function(state, id, value) {
  if(GetType(state,id) %in% c("numeric input")) {
    
    # a character vector of notes to be added to the status of id as validationNote
    note <- character(0)
    
    min <- as.numeric(GetMin(state, id))
    max <- as.numeric(GetMax(state, id))
    
    # function for rounding
    digs <- GetDecDigits(state, id)
    r <- function(x) {
      round(x, digs)
    }
    
    if(is.na(min)) {
      # MIN not available, so assume -Inf
      min <- -Inf
    }
    if(is.na(max)) {
      # MAX not available, so assume Inf
      max <- Inf
    }
    
    # Check out-of-bounds policy
    outofbounds <- GetOutOfBounds(state, id)
    outofb <- tolower(outofbounds)
    if(! outofb %in% c("nearest", "default or nearest", "na", "keep with error")) {
      stop("ValidateBoundaries: id=", id,
           " outofbounds should be one of 'nearest', 'default or nearest', 'na', or 'keep with error' but is ", 
           outofbounds)
    }
    
    # validated value to be updated
    validated <- NA_real_
    attributes(validated) <- attributes(value)
    
    if(outofb == "default or nearest") {
      defaultValue <- state%>%GetDefault(id)
    }
    
    if( !is.na(value) && value < (min-1e-12) ) {
      # use isTRUE below to cover the case of NA defaultValue
      if(outofb == "default or nearest" && isTRUE(defaultValue >= min && defaultValue <= max) ) {
        note <- c(note, 
                  paste0("WARN: ", r(value), " => ", r(defaultValue), ": replaced by default value, because too small."))
        validated <- defaultValue
      } else if(outofb == "default or nearest") {
        note <- c(note, 
                  paste0("WARN: ", r(value), " => ", r(min), ": replaced by the min limit (", r(min), 
                         "), because too small and the default (", r(defaultValue), ") is not in the valid range."))
        validated <- min
      } else if(outofb == "nearest") {
        note <- c(note, 
                  paste0("WARN: ", r(value), " => ", r(min), ": replaced by the min limit (", r(min), "), because too small."))
        validated <- min
      } else if(outofb == "na") {
        note <- c(note, 
                  paste0("WARN: ", r(value), " => ", NA_real_, ": replaced by NA, because too small."))
        validated <- NA_real_
      } else if(outofb == "keep with error") {
        note <- c(note, 
                  paste0("ERROR: ", r(value), " is below the lower limit for this parameter."))
        validated <- value
      }
    } else if(!is.na(value) && value > (max + 1e-12)) {
      if(outofb == "default or nearest" && isTRUE(defaultValue >= min && defaultValue <= max) ) {
        note <- c(note, 
                  paste0("WARN: ", r(value), " => ", r(defaultValue), ": replaced by default value, because too big."))
        validated <- defaultValue
      } else if(outofb == "default or nearest") {
        note <- c(note, 
                  paste0("WARN: ", r(value), " => ", r(max), ": replaced by the max limit (", r(max), 
                         "), because too big and the default (", defaultValue, ") is not in the valid range."))
        validated <- max
      } else if(outofb == "nearest") {
        note <- c(note, 
                  paste0("WARN: ", r(value), " => ", r(max), ": replaced by the max limit (", r(max), "), because too big."))
        validated <- max
      } else if(outofb == "na") {
        note <- c(note, 
                  paste0("WARN: ", r(value), " => ", NA_real_, ": replaced by NA, because too big."))
        validated <- NA_real_
      } else if(outofb == "keep with error") {
        note <- c(note, 
                  paste0("ERROR: ", r(value), " is above the upper limit for this parameter."))
        validated <- value
      }
    } else if(!is.na(value)) {
      note <- c(note, 
                paste0("OK: ", r(value), ": in valid range."))
      validated <- value
    }
    
    
    state%>%SetStatus(id, validationNote = note)
    
    validated
  } else {
    stop("ValidateBoundaries: id=",id," is not a numeric input.")
  }
  
}

#' Get the valid range note for a numeric input
#' @param state the state
#' @param id the id of the numeric input
#' @param spec the spec. Default is state$spec.
#' @return a character string with the valid range note.
#' @export
GetValidRangeNote <- function(state, id, spec = state$spec) {
  if(GetType(state,id) == "numeric input") {
    min <- as.numeric(GetMin(state, id))
    max <- as.numeric(GetMax(state, id))
    
    # function for rounding
    digs <- GetDecDigits(state, id)
    r <- function(x) {
      round(x, digs)
    }
    
    if(is.na(min)) {
      # MIN not available, so assume -Inf
      min <- -Inf
    }
    if(is.na(max)) {
      # MAX not available, so assume Inf
      max <- Inf
    }
    
    if( min <= max ) {
      note <- paste0("OK: ", "The valid range is [", r(min), ", ", r(max), "].") 
    } else {
      note <- paste0("ERROR: ", "An error occured in the calculation of the valid range [", r(min), ", ", r(max), "]. ", 
                     "Please, check the parameters used to define the upper and lower limits.")
    }
    note
  } else {
    NA_character_
  }
}
# #' Get the out-of-bounds note for a numeric input
# #' 
# #' @param state the state object.
# #' @param id the id of the numeric input.
# #' @param spec the spec. Default is state$spec.
# #' @return a character string with the out-of-bounds note.
# GetOutOfBoundsNote <- function(state, id, spec = state$spec) {
#   # Check out-of-bounds strategy
#   outofbounds <- GetOutOfBounds(state, id)
#   outofb <- tolower(outofbounds)
#   if(! outofb %in% c("nearest", "default or nearest", "na", "keep with error")) {
#     stop("ValidateBoundaries: id=", id, " outofbounds should be one of 'nearest', 'default or nearest', 'na', or 'keep with error' but is ", outofbounds)
#   }
#   if(outofb == "keep with erorr") {
#     paste0("Out of range values are kept with an error message.")
#   } else {
#     paste0("Out of range values are replaced by ", outofbounds, ".")
#   }
# }

#' Validate a text input value
#' @param state a state object
#' @param id the id of a text input parameter.  
#' @param value a character string or a vector of such.
#' @return a character string. 
ValidateText <- function(state, id, value) {
  if(GetType(state,id) == "text input") {
    v1 <- as.character(value[1])
    attributes(v1) <- attributes(value)
    
    # Enable green status icon.
    note <- paste0("OK:",toString(unname(v1)))
    state%>%SetStatus(id, validationNote = note)
    
    v1
  } else {
    stop("ValidateText called on id=",id,", which is not a text input.")
  }
}

#' Validate a radio input or select input value
#' @param state a state object
#' @param id the id of a radio or select input parameter.  
#' @param value a character vector of length 1.
#' @return if value is within the radio choices for id, the same value is returned, otherwise an error is raised.
#' @export 
ValidateRadio <- function(state, id, value) {
  if(GetType(state,id) %in% c("radio input", "select input")) {
    if(!is.character(value) || length(value) != 1) {
      stop("ValidateRadio: the value to validate must be a character string. ")
    } else if(!value %in% GetRadioChoices(state, id)) {
      stop("ValidateRadio: the value ", value, " is not from the radio choices for id=", id, ". ")
    } else {
      
      # Enable green status icon.
      note <- paste0("OK:",toString(unname(value)))
      state%>%SetStatus(id, validationNote = note)
      
      value
    }
  } else {
    stop("ValidateRadio called on id=",id,", which is not a radio or a select input.")
  }
}

#' Get the validated value of an input parameter id in a state object
#' @param state the state object.
#' @param id the id of the input parameter.
#' @return the validate value for id in state.
#' @export
GetValidated <- function(state, id) {
  state$validated[[id]]
}

SetValidated <- function(state, id, value) {
  state$validated[[id]] <- value
}

#' Get the status for an input parameter id in a state object
#' @param state the state object.
#' @param id the id of the input parameter.
#' @return a list with the status for id in state.
#' @export
GetStatus <- function(state, id) {
  state$status[[id]]
}

#' Set the status for an input parameter id in a state object
#' @param state the state object.
#' @param id the id of the input parameter.
#' @param ... a name-value pairs to update the status for id in state.
#' 
#' @details Existing name value-pairs in the status for id in state are updated with the new values or
#' kept unchanged if not specified in the ... argument.
#' 
#' @return nothing - this function only has side effects: updating the status for id in state.
#' @export
SetStatus <- function(state, id, ...) {
  nameValueList <- list(...)
  for(name in names(nameValueList)) {
    state$status[[id]][[name]] <- nameValueList[[name]]
  }
}

#' Get the current event for an input parameter id in a state object
#' 
#' @param state the state object.
#' @param id the id of the input parameter.
#' @return a character string, one of "USER", "SCDATA", "REPORT", "INIT", "DEFAULT", "MIN", "MAX".
#' 
#' @export
#' 
#' @details
#' This function is called from Process...Event functions.
GetEvent <- function(state, id) {
  state$event[[id]]
}

#' Set event for input parameter id in state
#' @param state the state object.
#' @param id the id of the input parameter.
#' @param value character string, one of "USER", "SCDATA", "REPORT", "INIT", "DEFAULT", "MIN", "MAX".
#' @return nothing - this function only has side effects: setting the \code{state$event[[id]]}.
#' 
#' @details
#' This function is supposed to be called before calling an observer code would call Process...Event functions.
#' 
#' @export
SetEvent <- function(state, id, value) {
  cat2("SetEvent(",id, ", ", value, ")\n")
  state$event[[id]] <- value
}

#' Get user input value for input parameter id in state.
#' @param state the state object.
#' @param id the id of the input parameter.
#' @return the guiInput value for id in state.
#' 
#' @export
GetGuiInput <- function(state, id) {
  state$guiInput[[id]]
}

SetGuiInput <- function(state, id, value) {
  state$guiInput[[id]] <- value
}

#' Get the id of the GUI input element associated with parameter id. 
#' 
#' The GUI input element id is the concatenation of state$stateId, '_', and id, 
#' unless a prefixGuiId is specified in state, in which case the GUI input element id is:
#' * id if state$prefixGuiId == ''
#' * the concatenation of state$prefixGuiId, '_', and id, otherwise.
#' 
#' @param state the state object.
#' @param id the id of the input parameter.
#' @return a character string.
#' @export
#' @md
GetGuiId <- function(state, id) {
  if(is.null(state$prefixGuiId)) {
    paste0(state$stateId, "_", id)
  } else if(state$prefixGuiId == "") {
    id
  } else {
    paste0(state$prefixGuiId, "_", id)
  }
}

#' Get the value for an id inputted from a report
#' 
#' @param state the state object.
#' @param id the id of the input parameter.
#' @return the reportInput value for id in state. 
#' 
#' @details This function is not supposed to be called by end users. Given that 
#' the reportInput is a reactiveValue, this function can only be called from
#' within a reactive context.
#' 
#' @export
GetReportInput <- function(state, id) {
  state$reportInput[[id]]
}

#' Set the value for an input parameter id read from a report
#' @param state the state object.
#' @param id the id of the input parameter.
#' @param value the value to set for id in state.
#' @param flagSynchronous a logical indicating whether the processing of the input, including validation
#' and setting the status, should be synchronous. Default is \code{getOption("MMVshiny.synchSetReportInput", FALSE)}.
#' Beaware that setting this to TRUE can lead to unexpected behavior if you have an observer on 
#' GetReportInput() for the same id.
#' @return nothing - this function only has side effects: setting the \code{state$reportInput[[id]]}. 
#' @details
#' This function should be called within a reactive context. 
#' 
#' @export
SetReportInput <- function(state, id, value, flagSynchronous = getOption("MMVshiny.synchSetReportInput", FALSE)) {
  cat2('Report input for id=',id,', value=', value,'\n')
  state$reportInput[[id]] <- value
  if(flagSynchronous) {
    ProcessReportInputEvent(state, id)
  }
}

#' Set the inputs of a state from a table of an uploaded report
#'
#' Applies the rows of a report table with the columns Parameter, Value and Source (the layout of the
#' "Global inputs" table of the Additional Information sheet of a report) to the matching inputs of a
#' state, typically the global state (see the section "Global state" of \code{\link{InitState}}).
#'
#' @param state the state object.
#' @param table a data.frame with one row per parameter.
#' @param labelCol,valueCol,sourceCol character strings; the names of the columns of \code{table} with the
#' report label of the parameter (matched against the REPORTLABEL column of \code{state$spec}), its value and
#' its source (see below). If \code{table} has no \code{sourceCol} column, all rows are applied with the
#' source "Report input".
#' @param applySources character vector. Rows with another source (in particular "Default value") are not
#' applied, so the default expression of the input stays in effect and keeps following the inputs it
#' depends on. Default: \code{c("User input", "Report input")}.
#' @param flagSynchronous logical; whether each input is validated, displayed and its info icon updated
#' right away (see \code{\link{SetReportInput}}). Default \code{TRUE}.
#' @param revertOthers logical; whether the inputs of \code{state} that no row applies (rows with another
#' source, in particular "Default value", rows that are rejected or missing from the table) are set back to
#' their default value. Default \code{TRUE}: the table replaces the values of an earlier upload.
#'
#' @details
#' For each applied row, the source of the input becomes the source of the row (so that a report
#' generated after the upload has the same sources) and the value goes through the normal validation of
#' the input (MIN, MAX, OUTOFBOUNDS), exactly as if it had been typed. Values are converted according to
#' the type of the input; a value that cannot be converted is rejected. Rows whose label matches no input of
#' \code{state} (e.g. the rows of other tables of the same sheet) are ignored. An error while applying a
#' row rejects that row only.
#'
#' Consecutive uploads: with \code{revertOthers = TRUE} the inputs that are not applied by the table (e.g. one
#' that was set by the previous report and has the source "Default value" in this one) return to their
#' default, so that after the call the state depends on this table only. If the limits of an input depend on
#' another input of the table (e.g. a lower threshold that must stay below an upper one), a value rejected or
#' clamped by the limits in force when it was applied is applied again after the other rows, until nothing
#' changes (with \code{flagSynchronous = TRUE}), so that the result does not depend on the order of the rows
#' or on the values of the previous report. A value that stays outside its limits is clamped as when typed,
#' and says so in the \code{note} of the result.
#'
#' This function should be called within a reactive context (e.g. an observer processing the upload).
#'
#' @return invisibly, a data.frame with one row per row of \code{table} with a non-missing label and the columns
#' \code{label}, \code{id} (\code{NA} if no input matches), \code{status} (one of "applied", "skipped",
#' "ignored", "rejected") and \code{note}.
#'
#' @examples
#' spec <- data.table::data.table(
#'   ID = "N", TYPE = "numeric input", REPORTLABEL = "Number", GUILABEL = "Number", STATUSICON = FALSE,
#'   VALEXPR = "5", DEFAULTVALUENOTE = NA_character_, MIN = "0", MINNOTE = NA_character_, MAX = "10",
#'   MAXNOTE = NA_character_, DECDIGITS = 0, OUTOFBOUNDS = "nearest", SCFILTER = NA_character_,
#'   SCVALUE = NA_character_, ExprVAL = "5", ExprDEFNOTE = "NA_character_", ExprMIN = "0",
#'   ExprMINNOTE = "NA_character_", ExprMAX = "10", ExprMAXNOTE = "NA_character_")
#' state <- InitState(spec, stateId = "stateExample")
#' tbl <- data.frame(Parameter = c("Number", "Other"), Value = c(7, 1), Source = "User input")
#' shiny::isolate(SetReportInputs(state, tbl, flagSynchronous = FALSE))
#' @export
SetReportInputs <- function(state, table, labelCol = "Parameter", valueCol = "Value", sourceCol = "Source",
                            applySources = c("User input", "Report input"), flagSynchronous = TRUE,
                            revertOthers = TRUE) {
  table <- as.data.frame(table, stringsAsFactors = FALSE)
  if(!all(c(labelCol, valueCol) %in% names(table))) {
    stop("SetReportInputs: table must have the columns ", labelCol, " and ", valueCol, ".")
  }
  inputTypes <- c("numeric input", "text input", "radio input", "select input", "checkbox input")
  spec <- state$spec
  labels <- as.character(table[[labelCol]])
  rows <- which(!is.na(labels) & nzchar(labels))
  res <- data.frame(label = labels[rows], id = NA_character_, status = "ignored", note = NA_character_,
                    stringsAsFactors = FALSE)

  # Plan: the rows to apply, with their converted values
  plan <- list()
  for(k in seq_along(rows)) {
    i <- rows[k]
    ids <- spec[REPORTLABEL == labels[i] & TYPE %in% inputTypes, ID]
    if(length(ids) == 0) {
      next
    }
    if(length(ids) > 1) {
      res$status[k] <- "rejected"
      res$note[k] <- paste0("the label matches several inputs: ", paste(ids, collapse = ", "))
      next
    }
    id <- ids
    res$id[k] <- id

    source <- if(sourceCol %in% names(table)) as.character(table[[sourceCol]][i]) else "Report input"
    if(is.na(source) || !source %in% applySources) {
      res$status[k] <- "skipped"
      res$note[k] <- paste0("source is '", source, "'")
      next
    }

    raw <- table[[valueCol]][i]
    type <- GetType(state, id)
    value <- if(type == "numeric input") {
      suppressWarnings(as.numeric(raw))
    } else if(type == "checkbox input") {
      as.logical(raw)
    } else {
      as.character(raw)
    }
    if(length(value) != 1 || is.na(value)) {
      res$status[k] <- "rejected"
      res$note[k] <- paste0("value '", raw, "' is missing or not a valid ", type)
      next
    }
    plan[[length(plan) + 1L]] <- list(k = k, id = id, source = source, value = value)
  }

  # Inputs that no row applies go back to their default, so that the table replaces the values of an
  # earlier upload instead of mixing with them (a row with source "Default value" means "the default").
  if(isTRUE(revertOthers)) {
    planned <- vapply(plan, function(p) p$id, character(1))
    for(id in setdiff(spec[TYPE %in% inputTypes, ID], planned)) {
      if(!identical(GetSource(state, id), "Default value")) {
        RevertToDefault(state, id)
      }
    }
  }

  apply1 <- function(p) {
    tryCatch({
      SetStatus(state, p$id, reportSource = p$source)
      SetEvent(state, p$id, "REPORT")
      SetReportInput(state, p$id, p$value, flagSynchronous = flagSynchronous)
      NULL
    }, error = function(e) conditionMessage(e))
  }
  same <- function(p) {
    now <- shiny::isolate(Get(state, p$id))
    attributes(now) <- NULL
    isTRUE(all.equal(now, p$value, tolerance = 1e-9))
  }

  for(p in plan) {
    err <- apply1(p)
    res$id[p$k] <- p$id
    if(is.null(err)) {
      res$status[p$k] <- "applied"
    } else {
      res$status[p$k] <- "rejected"
      res$note[p$k] <- err
    }
  }

  # Limits can depend on other inputs of the table (e.g. a lower threshold below an upper one): a value
  # validated against the limits of the previous report is applied again until nothing changes, so that
  # the result does not depend on the order of the rows. Needs the synchronous validation.
  if(isTRUE(flagSynchronous)) {
    applied <- Filter(function(p) res$status[p$k] == "applied", plan)
    previous <- NULL
    for(pass in seq_along(applied)) {
      pending <- Filter(function(p) !same(p), applied)
      current <- vapply(pending, function(p) as.character(shiny::isolate(Get(state, p$id))), character(1))
      if(length(pending) == 0 || identical(current, previous)) {
        break
      }
      previous <- current
      for(p in pending) {
        apply1(p)
      }
    }
    for(p in applied) {
      if(!same(p)) {
        res$note[p$k] <- paste0("value ", p$value, " was changed by the validation to ",
                                shiny::isolate(Get(state, p$id)))
      }
    }
  }

  invisible(res)
}

# Set an input back to its default value (source "Default value"), as after a change of its default.
RevertToDefault <- function(state, id) {
  SetEvent(state, id, "DEFAULT")
  validated <- Validate(state, id, "DEFAULT")
  SetDisplayed(state, id, validated)
  SetInfoIcon(state, id)
  SetEvent(state, id, NA_character_)
  invisible(validated)
}

#' Get the reset count for an input parameter id in state
#' 
#' @param state the state object.
#' @param id the id of the input parameter.
#' 
#' @return the reset count for id in state.
#' 
#' @details This function is not supposed to be called by end users but from 
#' automatically generated observers. Since the resetCount is a reactiveValue,
#' this function can only be called from within a reactive context.
#' 
#' @export
GetResetCount <- function(state, id) {
  state$resetCount[[id]]
}
IncrementResetCount <- function(state, id) {
  state$resetCount[[id]] <- state$resetCount[[id]] + 1
}

#' Get the GUILABEL for one or several ID's in the spec
#' @param state a state object.
#' @param ids a character vector indicating ids for which the GUILABEL should be returned.
#' @param spec the parameter specification table. Default: `state$spec`.
#' @return a character vector
#'
#' @export
GetGuiLabel <- function(state, ids, spec = state$spec) {
  spec[.(ids), GUILABEL, on = "ID"]
}

#' Get the REPORTLABEL for one or several ID's in the spec
#' @param state a state object.
#' @param ids a character vector indicating ids for which the REPORTLABEL should be returned.
#' @param spec the parameter specification table. Default: `state$spec`.
#' @return a character vector
#' @export
GetReportLabel <- function(state, ids, spec = state$spec) {
  spec[.(ids), REPORTLABEL, on = "ID"]
}

#' Get the possible choices for a radio input from the state specification
#' 
#' @param state the state object.
#' @param id the id of the radio input parameter.
#' @param spec the parameter specification table. Default: `state$spec`.
#' 
#' @return a character vector of the possible choices for the radio input.
#' @export
GetRadioChoices <- function(state, id, spec = state$spec) {
  if(GetType(id = id, spec = spec) %in% c("radio input", "select input")) {
    as.character(strsplit(spec[.(id), RADIOVALUES, on = "ID"], split = ":", fixed = TRUE)[[1]])
  } else {
    stop("GetRadioChoices called for a non-radio/select input ", id)
  }
}

#' Evaluate the default expression for an input parameter in a state
#' 
#' @param state the state object.
#' @param id the id of the input parameter.
#' 
#' @details This function is not supposed to be called by end users. It is used by
#' automatically generated observer code. Since this function evaluates a reactive
#' expression it can only be called within a reactive context.
#' 
#' @return the result of evaluating the default expression for id in state. If the
#' default expression evaluates to NULL \code{NAVal(state, id)} is returned.
#' @export
GetDefault <- function(state, id) {
  if(is.function(state$default[[id]])) {
    value <- state$default[[id]]()
  } else {
    value <- state$default[[id]]
  }
  
  if(is.null(value)) {
    value <- NAVal(state, id = id)
  }
  
  value
}

#' Evaluate the default note expression for an input parameter in a state
#' 
#' @param state the state object.
#' @param id the id of the input parameter.
#' 
#' @details This function is not supposed to be called by end users. It is used by
#' automatically generated observer code. Since this function evaluates a reactive
#' expression it can only be called within a reactive context.
#' 
#' @return the result of evaluating the default note expression for id in state. 
#' @export
GetDefaultNote <- function(state, id) {
  if(is.function(state$defaultNote[[id]])) {
    as.character(state$defaultNote[[id]]())
  } else {
    as.character(state$defaultNote[[id]])
  }
}

#' Get the displayed value in a GUI input field for an input parameter id in a state object.
#' @param state the state object.
#' @param id the id of the input parameter.
#' @return the displayed for id. 
#' @export
GetDisplayed <- function(state, id) {
  state$displayed[[id]]
}

# synchronous: if TRUE, the displayed value and its colour are pushed to the browser right here
# (PushDisplayed()), instead of by an observer of the displayed and source reactive values
# (ProcessDisplayedChangedEvent()). state$displayed is still written, since GetDisplayed() is read
# elsewhere, but in this mode no observer should be created for the "displayed" observer type of
# GenerateScriptCreatingObservers(), or the push happens twice. Set state$synchronousDisplayed <- TRUE
# to make this the default for all calls on a state.
# The observer mode (default) is the more generally usable one, at a small overhead. Apps in which
# several states share the same GUI inputs and one active state controls them at a time (e.g.
# MMVSola) cannot easily use the synchronous mode: SetDisplayed() is also called on non-active
# states (e.g. fresh states created while processing an uploaded file), a direct push would
# overwrite the inputs of the active state, and repainting the inputs when the active state changes
# is not clearly feasible.
SetDisplayed <- function(state, id, value, synchronous = isTRUE(state$synchronousDisplayed)) {
  attributes(value) <- NULL
  
  if(state%>%GetType(id) == "numeric input") {
    # function for rounding
    digs <- GetDecDigits(state, id)
    rounded <- round(value, digs)
    state$displayed[[id]] <- rounded
    
  } else if(state%>%GetType(id) %in% c("text input", "radio input", "select input", "checkbox input")) {
    state$displayed[[id]] <- value
  } else {
    stop("SetDisplayed: id=",id," is not a numeric input, text input, radio input, select input, or checkbox input.")
  }
  
  if(isTRUE(synchronous)) {
    state%>%PushDisplayed(id)
  }
}


#' Create an input field and, optionally, a status icon according to the type of id in a spec
#'
#' @details
#' Select inputs are created with \code{selectize = FALSE} unless the caller explicitly overrides
#' it via \code{...}. This is not a styling choice - see \code{\link{GenerateJavaScriptEventHandlers}}
#' for why: the \code{count<ID>} mechanism that tells a real user edit apart from a server-pushed
#' update relies on a native browser event a selectize-enhanced select also fires for a
#' programmatic update, defeating the distinction.
#'
#' @param state the state object. Can be missing, in which case, the function assumes that the
#' create UI element is global for all states, so that the id of the element is equal to the argument
#' \code{id}. If state is provided, the id of the created element will be \code{GetGuiId(state, id)}.
#' @param id the id of the input parameter for which an input field will be created.
#' @param spec the specification object. Default is \code{state$spec}.
#' @param useLabel logical indicating whether to use the GUILABEL from the spec. Default is TRUE.
#' @param iconValign the vertical alignment of the status icon. Default is "middle". This argument is only
#' used if \code{spec[ID == id, STATUSICON == TRUE]}.
#' @param ... additional arguments to be passed to the input function.
#' 
#' @return a list of td elements: one for the input and, another one for the status icon. If
#' \code{spec[ID == id, STATUSICON == FALSE]}, only a single td element is returned.
#' 
#' @export
#' @md
CreateUIInput <- function(state, id, spec = state$spec, useLabel = TRUE, iconValign="middle", ...) {
  guiId <- if(missing(state) || is.null(state)) {
    id
  } else {
    GetGuiId(state, id)
  }
  
  if( !is.data.frame(spec) ) {
    stop("CreateInput: spec should be a data.frame.")
  }
  spec <- as.data.table(spec)
  if(!id %in% spec$ID) {
    stop("CreateInput: id=",id, " not found in supplied spec object.")
  }
  
  if(useLabel) {
    label <- spec[.(id), GUILABEL, on = "ID"]
  } else {
    label <- NULL
  }
  
  
  listArgs <- list(inputId = guiId, label = label, value = NAVal(id = id, spec = spec))
  list... <- list(...)
  
  for(name in names(list...)) {
    # Overwrite the default value with the value from the list...
    listArgs[[name]] <- list...[[name]]
  }
  
  el <- if(GetType(id = id, spec = spec) == "text input") {
    do.call(textInput, listArgs)
  } else if(GetType(id = id, spec = spec) == "numeric input") {
    if(!"step" %in% names(listArgs)) {
      listArgs$step <- "any"
    }
    do.call(numericInput, listArgs)
  } else if(GetType(id = id, spec = spec) == "radio input") {
    if(!"choices" %in% names(listArgs)) {
      listArgs$choices <- GetRadioChoices(id = id, spec = spec)
    }
    if(!"selected" %in% names(listArgs)) {
      listArgs$selected <- NA_character_
    }
    # make sure that there is no value element as this is not used in radioButtons
    listArgs$value <- NULL
    do.call(radioButtons, listArgs)
  }
  
  else if(GetType(id = id, spec = spec) == "select input") {
    if(!"choices" %in% names(listArgs)) {
      listArgs$choices <- GetRadioChoices(id = id, spec = spec)
    }
    if(!"selected" %in% names(listArgs)) {
      listArgs$selected <- NA_character_
    }
    # IMPORTANT: Shiny's selectInput() uses selectize.js by default. In that mode the
    # underlying <select> element is hidden (display: none), so CSS like background-color
    # applied to the <select> won't be visible. MMVshiny relies on background-color to
    # indicate default/derived values (e.g., azure), therefore we disable selectize by
    # default for "select input".
    if(!"selectize" %in% names(listArgs)) {
      listArgs$selectize <- FALSE
    }
    
    # make sure that there is no value element as this is not used in selectInput
    listArgs$value <- NULL
    do.call(selectInput, listArgs)
  } else if(GetType(id = id, spec = spec) == "checkbox input") {
    if(is.na(listArgs$value)) listArgs$value <- FALSE
    do.call(checkboxInput, listArgs)
  } else if(GetType(id = id, spec = spec) == "action button input") {
    # actionButton does not use a value argument
    listArgs$value <- NULL
    do.call(actionButton, listArgs)
  }
  
  if(spec[.(id), STATUSICON, on = "ID"]) {
    list(tags$td(class = "mmv-input-cell", el), tags$td(class = "mmv-icon-cell", valign = iconValign, uiOutput(paste0(guiId,"icon"))))
  } else {
    list(tags$td(class = "mmv-input-cell", el))
  }
}

#' Generate JS code for event handlers on the client's browser side
#'
#' @details
#' For each input id, this generates a small counter (\code{n<ID>}) bound to that input's own
#' native browser event - \code{change} for select/checkbox/radio inputs, \code{click} for action
#' button inputs, \code{blur}/\code{keyup} (Enter) for numeric/text inputs - and reported to the
#' server as \code{input$count<ID>}, incremented on every such event.
#'
#' The reason to trigger server-side logic off this counter instead of off \code{input$ID}
#' directly: an MMVshiny input is typically updated from two directions - a real user edit, and a
#' server-side \code{update*Input()} push (a calculated default, a value restored from a file, a
#' value copied from another compound) - and Shiny's own \code{input$ID} reports both
#' indistinguishably. A server-side \code{update*Input()} call never dispatches the native event
#' the counter is bound to, so the counter can only ever be incremented by a genuine user
#' interaction - by construction, not by a suppression flag that has to be armed before every push
#' and is only as reliable as the assumption that exactly one echo will follow it (see
#' \code{\link{GenerateScriptCreatingObservers}}'s \code{"countID"} observer type for the
#' corresponding server-side half, which triggers on this counter and then reads \code{input$ID}
#' directly, trusting it already reflects the same edit).
#'
#' \strong{Limitation:} this does not work on a selectize-enhanced \code{<select>}. A selectize
#' widget's client-side value-sync path re-dispatches the underlying select's native \code{change}
#' event when its value is set programmatically, so a server-pushed \code{updateSelectInput()}
#' fires the same event a real pick does and the counter can no longer tell them apart (verified
#' empirically). This is why \code{\link{CreateUIInput}} defaults \code{selectize} to \code{FALSE}
#' for every select input it generates - a consumer wiring a select-type input into this same
#' pattern outside \code{CreateUIInput()} needs to disable selectize on it too, or the distinction
#' silently stops working (see MedicinesForMalariaVenture/MMVFree#63 and #66 for a live example of
#' exactly this bug and its fix).
#'
#' Also note the bindings generated here attach directly to each input element and only work for
#' elements present in the DOM at page load - they do not survive an input being destroyed and
#' recreated (e.g. one embedded in a \code{DT::renderDT()} table that gets redrawn on
#' \code{DT::replaceData()}). See \url{https://github.com/MMVverse/MMVshiny/issues/3} for the open
#' proposal to support event-delegation-based binding for that case.
#'
#' @param spec parameter specification.
#' @param ids a character vector of ids for which event handlers should be generated. Default
#' is all input parameters in spec, i.e. \code{spec[grepl("input", TYPE), ID]}.
#' @param filename a character string path to an R-file where the R-code will be generated. If
#' not specified a tempfile is created.
#'
#' @return a character string - the filepath to the generated R-script (same as filename if this
#' argument was provided).
#' @export
GenerateJavaScriptEventHandlers <- function(spec, ids = spec[grepl("input", TYPE), ID], filename) {
  
  spec <- as.data.table(spec)
  
  
  if(missing(filename)) {
    filename <- tempfile(pattern = "HandleEvents", fileext = ".js")
  }
  if(!dir.exists(dirname(filename))) {
    dir.create(dirname(filename), recursive = TRUE)
  }
  
  sink(filename) 
  
  cat("// This script is automatically generated by the function GenerateJavaScriptBlurHandlers.\n")
  cat("// This script should be included via a call to htmltools::includeScript.\n\n")
  
  cat("$(document).ready(function() {\n\n")
  
  cat("  // initialize a counter for each input from spec\n")
  
  codeNumericTextInput <-
    'var nID = 0;
   // create a handler
   $("#ID").bind("blur keyup", function(e) {
     if (e.type === "blur" || e.keyCode === 13) {
       // increment the counter each time input loses focus
       nID++;
       Shiny.onInputChange("countID", nID);
     }
   });
  '
  
  codeRadioInput <- 
    'var nID = 0;
   // create a handler. Bind to "change", not "click": a click on a radio fires before Shiny has
   // received the new value, so the server would read the previous input$ID (see issue #31).
   $("#ID").bind("change", function(e) {
     // increment the counter each time the selected radio option changes
     nID++;
     Shiny.onInputChange("countID", nID);
   });
  '
  
  codeSelectInput <- 
    'var nID = 0;
   // create a handler 
   $("#ID").bind("change", function(e) {
     // increment the counter each time selection changes
     nID++;
     Shiny.onInputChange("countID", nID);
   });
  '
  
    
  codeCheckboxInput <-
    'var nID = 0;
   // create a handler
   $("#ID").bind("change", function(e) {
     // increment the counter each time checkbox state changes
     nID++;
     Shiny.onInputChange("countID", nID);
   });
  '

  codeActionButton <-
    'var nID = 0;
   // create a handler
   $("#ID").bind("click", function(e) {
     // increment the counter each time button is clicked
     nID++;
     Shiny.onInputChange("countID", nID);
   });
  '

for(id in ids) {

    if( GetType(id = id, spec = spec) %in% c("numeric input", "text input") ) {
      codeToPut <- gsub('ID', id, codeNumericTextInput, fixed = TRUE)
      cat(codeToPut)
    } else if(GetType(id = id, spec = spec) %in% c("radio input")) {
      codeToPut <- gsub('ID', id, codeRadioInput, fixed = TRUE)
      cat(codeToPut)
    } else if(GetType(id = id, spec = spec) %in% c("select input")) {
      codeToPut <- gsub('ID', id, codeSelectInput, fixed = TRUE)
      cat(codeToPut)
    } else if(GetType(id = id, spec = spec) %in% c("checkbox input")) {
      codeToPut <- gsub('ID', id, codeCheckboxInput, fixed = TRUE)
      cat(codeToPut)
    } else if(GetType(id = id, spec = spec) %in% c("action button input")) {
      codeToPut <- gsub('ID', id, codeActionButton, fixed = TRUE)
      cat(codeToPut)
    }
  }    
  cat("});\n")
  
  sink()
  
  filename
}

#' Generate observeEvent calls and store them in an R-file to be sourced from within shiny server or state environment
#'
#' @details
#' The \code{"countID"} observer type is what turns a real user edit into a
#' \code{ProcessGuiInputEvent()} call: it triggers on \code{input$count<ID>} (a counter incremented
#' only by the input's own native browser event - see \code{\link{GenerateJavaScriptEventHandlers}})
#' rather than on \code{input$ID} directly, so it never mistakes a server-side
#' \code{update*Input()} push for a user action. See \code{\link{GenerateJavaScriptEventHandlers}}
#' for the full rationale and its one limitation (selectize-enhanced selects).
#'
#' @param spec parameter specification.
#' @param inputObjectName a character string indicating the name of the shiny input object (default "input").
#' @param outputObjectName a character string indicating the name of the shiny output object (default "output").
#' @param stateObjectName a character string indicating the name of the MMVSola state object (default: "state").
#' @param ids a character vector of ids for which observers should be generated.
#' @param observerTypes a character vector of observer types to be generated. Possible values
#' are "countID", "default", "displayed", "SCInput", "reportInput", "resetCount", "min", "max". Bye default, this
#' is a vector of all of these. Some observer types may not be relevant for some input types, for example,
#' "min" and "max" are only relevant for numeric inputs, and countID and displayed are only relevant for inputs
#' with a GUI label.
#' @param useSafeShiny logical, default \code{FALSE}. When \code{FALSE}, generated observers are
#' unchanged from before this argument existed: plain \code{observeEvent(...)} calls, where an
#' uncaught error inside one terminates the whole Shiny session (see
#' \href{https://github.com/MMVverse/MMVshiny/issues/9}{issue #9} for the underlying mechanism).
#' When \code{TRUE}, each generated observer becomes
#' \code{SafeShiny::SafeObserveEvent(...)} (see the
#' \href{https://github.com/pmxlab/SafeShiny}{SafeShiny} package) instead: an uncaught error is
#' caught and recorded as an \code{"ERROR:"} validation note on the affected parameter's own
#' \code{state$status}, refreshing its existing status icon, rather than crashing the session.
#' \code{shiny::req()}/\code{shiny::validate()}'s intentional silent-stop conditions are
#' unaffected either way. Requires the \code{SafeShiny} package to be installed when \code{TRUE};
#' errors clearly at generation time otherwise rather than silently falling back to \code{FALSE}'s
#' behavior.
#' @param filename a character string path to an R-file where the R-code will be generated. If
#' not specified a tempfile is created.
#' @param seedable logical, default \code{FALSE}. If \code{TRUE}, the default, min and max
#' observers are generated so that in a seeded state (see \code{\link{InitState}}, section "Seeded
#' states") their first run is skipped when safe. Unseeded states are not affected.
#'
#' @return a character string - the filepath to the generated R-script (same as filename if this
#' argument was provided).
#' @export
GenerateScriptCreatingObservers <- function(
    spec,
    inputObjectName = 'input',
    outputObjectName = 'output',
    stateObjectName = 'state',
    ids = unique(spec$ID),
    observerTypes = c("countID", "default", "displayed", "SCInput", "reportInput", "resetCount", "min", "max"),
    useSafeShiny = FALSE,
    filename,
    seedable = FALSE) {

  if(missing(filename)) {
    filename <- tempfile(pattern = "GenerateScriptCreatingObservers_", fileext = ".R")
  }
  if(!dir.exists(dirname(filename))) {
    dir.create(dirname(filename), recursive = TRUE)
  }

  if(isTRUE(useSafeShiny) && !requireNamespace("SafeShiny", quietly = TRUE)) {
    stop(
      "GenerateScriptCreatingObservers: useSafeShiny = TRUE requires the 'SafeShiny' package ",
      "(https://github.com/pmxlab/SafeShiny) to be installed. Install it (e.g. ",
      "remotes::install_github(\"pmxlab/SafeShiny\")) or call with useSafeShiny = FALSE."
    )
  }

  spec <- as.data.table(spec)


  sink(filename)
  cat("# This script is automatically generated by the function GenerateScriptCreatingObservers\n")
  cat("# This script should be sourced via `source('",filename,"', local=TRUE)` from within a\n", 
      "# shiny server function.\n\n")
  
  codeTemplates <- list(
    countID = 
      '
  observeEvent(inputObj$countID, {
    cat2("\\nUSER INPUT on ID (count=", inputObj$countID, "): ", sep="")
    ProcessGuiInputEvent(s = stateObj, input = inputObj, output = outputObj, session = session, id = "ID")
  }, ignoreInit = TRUE)',

    default =  
      '
  observeEvent(GetDefault(stateObj, "ID"), {
    cat2("\\nDEFAULT CHANGED on ID: ", GetDefault(stateObj, "ID"), " ")
    ProcessDefaultChangedEvent(s = stateObj, id = "ID")
  })',
    
    displayed =  
      '
  observeEvent(list(GetDisplayed(stateObj, "ID"), GetSource(stateObj, "ID")), {
    cat2("\\nDISPLAYED CHANGED on ", GetGuiId(stateObj, "ID"), ":", GetDisplayed(stateObj, "ID"), " ")
    ProcessDisplayedChangedEvent(s = stateObj, id = "ID")
  })',
    
    SCInput = 
      '
  observeEvent(GetSCInput(stateObj, "ID"), {
    cat2("\\nSC INPUT on ID: ", GetSCInput(stateObj, "ID"), " ")
    ProcessSCInputEvent(s = stateObj, id = "ID")
  }, ignoreInit = FALSE)',
    
    reportInput =  
      '
  observeEvent(GetReportInput(stateObj, "ID"), {
    cat2("\\nREPORT INPUT on ID: ", GetReportInput(stateObj, "ID"), " ")
    ProcessReportInputEvent(s = stateObj, id = "ID")
  }, ignoreInit = FALSE)',
    
    resetCount =  
      '
  observeEvent(GetResetCount(stateObj, "ID"), {
    cat2("\\nRESET on ID: ", GetResetCount(stateObj, "ID"), " ")
    ProcessResetEvent(s = stateObj, id = "ID")
  })',
    
    min = 
      '
  observeEvent(GetMin(stateObj, "ID"), {
    cat2("\\nMIN CHANGED on ID: ", GetMin(stateObj, "ID"), " ")
    ProcessMinChangedEvent(s = stateObj, id = "ID")
  })',
    
    max =
      '
  observeEvent(GetMax(stateObj, "ID"), {
    cat2("\\nMAX CHANGED on ID: ", GetMax(stateObj, "ID"), " ")
    ProcessMaxChangedEvent(s = stateObj, id = "ID")
  })'
  )

  # Same observer bodies as codeTemplates above, but as SafeShiny::SafeObserveEvent() calls
  # with an onError that reproduces the state$status[[id]]/SetInfoIcon() bookkeeping
  # Validate() already does on the happy path - used only when useSafeShiny = TRUE, leaving
  # codeTemplates (and so the useSafeShiny = FALSE code path) completely untouched.
  onErrorArg <-
    ', onError = function(e) {
    stateObj %>% SetStatus("ID", validationNote = paste0("ERROR: ", conditionMessage(e)))
    stateObj %>% SetInfoIcon("ID")
  }'
  safeCodeTemplates <- list(
    countID =
      paste0(
        '
  SafeShiny::SafeObserveEvent(inputObj$countID, {
    cat2("\\nUSER INPUT on ID (count=", inputObj$countID, "): ", sep="")
    ProcessGuiInputEvent(s = stateObj, input = inputObj, output = outputObj, session = session, id = "ID")
  }', onErrorArg, ', label = "userInput ID", ignoreInit = TRUE)'),

    default =
      paste0(
        '
  SafeShiny::SafeObserveEvent(GetDefault(stateObj, "ID"), {
    cat2("\\nDEFAULT CHANGED on ID: ", GetDefault(stateObj, "ID"), " ")
    ProcessDefaultChangedEvent(s = stateObj, id = "ID")
  }', onErrorArg, ', label = "default ID")'),

    displayed =
      paste0(
        '
  SafeShiny::SafeObserveEvent(list(GetDisplayed(stateObj, "ID"), GetSource(stateObj, "ID")), {
    cat2("\\nDISPLAYED CHANGED on ", GetGuiId(stateObj, "ID"), ":", GetDisplayed(stateObj, "ID"), " ")
    ProcessDisplayedChangedEvent(s = stateObj, id = "ID")
  }', onErrorArg, ', label = "displayed ID")'),

    SCInput =
      paste0(
        '
  SafeShiny::SafeObserveEvent(GetSCInput(stateObj, "ID"), {
    cat2("\\nSC INPUT on ID: ", GetSCInput(stateObj, "ID"), " ")
    ProcessSCInputEvent(s = stateObj, id = "ID")
  }', onErrorArg, ', label = "SCInput ID", ignoreInit = FALSE)'),

    reportInput =
      paste0(
        '
  SafeShiny::SafeObserveEvent(GetReportInput(stateObj, "ID"), {
    cat2("\\nREPORT INPUT on ID: ", GetReportInput(stateObj, "ID"), " ")
    ProcessReportInputEvent(s = stateObj, id = "ID")
  }', onErrorArg, ', label = "reportInput ID", ignoreInit = FALSE)'),

    resetCount =
      paste0(
        '
  SafeShiny::SafeObserveEvent(GetResetCount(stateObj, "ID"), {
    cat2("\\nRESET on ID: ", GetResetCount(stateObj, "ID"), " ")
    ProcessResetEvent(s = stateObj, id = "ID")
  }', onErrorArg, ', label = "reset ID")'),

    min =
      paste0(
        '
  SafeShiny::SafeObserveEvent(GetMin(stateObj, "ID"), {
    cat2("\\nMIN CHANGED on ID: ", GetMin(stateObj, "ID"), " ")
    ProcessMinChangedEvent(s = stateObj, id = "ID")
  }', onErrorArg, ', label = "min ID")'),

    max =
      paste0(
        '
  SafeShiny::SafeObserveEvent(GetMax(stateObj, "ID"), {
    cat2("\\nMAX CHANGED on ID: ", GetMax(stateObj, "ID"), " ")
    ProcessMaxChangedEvent(s = stateObj, id = "ID")
  }', onErrorArg, ', label = "max ID")')
  )

  if(isTRUE(useSafeShiny)) {
    codeTemplates <- safeCodeTemplates
  }

  # Observers of a seeded state (see InitState(seed = TRUE)) skip their first run only if the
  # value of their event expression is identical to the snapshot value: the state can be changed
  # between InitState() and the first flush (e.g. SC raw data set synchronously in the same
  # observer), in which case the first run is needed. The event expression is evaluated on every
  # run, which also registers the dependencies. resetCount observers always run: their handler
  # is a no-op unless the event is "INIT", which a seeded state does not have.
  if(isTRUE(seedable)) {
    getter <- c(default = "GetDefault", min = "GetMin", max = "GetMax")
    for(obsType in names(getter)) {
      guardOpen <- paste0(', {\n    if(!SkipSeededRun(stateObj, "', obsType, '", "ID", ', getter[[obsType]], '(stateObj, "ID"))) {\n')
      tpl <- sub(", \\{\\n", guardOpen, codeTemplates[[obsType]])
      codeTemplates[[obsType]] <- sub("\\n  \\}", "\n    }\n  }", tpl)
    }
  }

  for(id in ids) {
    type <- GetType(id = id, spec = spec)
    
    cat('\n\n# ', id, " - ", type, " ---- ")
    
    # Assemble the code to put
    code <- ""
    if( type %in% c("numeric input", "text input", "radio input", "select input", "action button input", "checkbox input") ) {
      
      if( "countID" %in% observerTypes ) {
        code <- paste(code, codeTemplates$countID, "\n")
      }
      if( "displayed" %in% observerTypes && type != "action button input") {
        code <- paste(code, codeTemplates$displayed, "\n")
      }
      if( type == "numeric input" ) {
        if( "min" %in% observerTypes ) {
          code <- paste(code, codeTemplates$min, "\n")
        }
        if( "max" %in% observerTypes ) {
          code <- paste(code, codeTemplates$max, "\n")
        }
      }

      for( obsType in setdiff(observerTypes, c("countID", "displayed", "min", "max")) ) {
        code <- paste(code, codeTemplates[[obsType]], "\n")
      }
    } 
    
    codeToPut <- gsub('ID', id, code, fixed = TRUE)
    codeToPut <- gsub('inputObj', inputObjectName, codeToPut, fixed = TRUE)
    codeToPut <- gsub('outputObj', outputObjectName, codeToPut, fixed = TRUE)
    codeToPut <- gsub('stateObj', stateObjectName, codeToPut, fixed = TRUE)
    
    cat(codeToPut)
  }
  
  sink()
  
  filename
}

#' Generate a R script calling renderUI for each status icon in a spec
#' @param spec parameter specification table.
#' @param prefixGuiId a character string indicating the prefix for the gui id (default ""). 
#' @param outputObjectName a character string indicating the name of the shiny output object (default "output").
#' @param stateObjectName a character string indicating the name of the MMVSola state object (default: "state").
#' @param ids a character vector of ids for which status icons should be rendered. Default is all ids in spec with
#' STATUSICON == TRUE.
#' @param useSafeShiny logical, default \code{FALSE}. When \code{FALSE}, generated icon renders
#' are unchanged from before this argument existed: plain \code{renderUI(...)} calls. When
#' \code{TRUE}, each becomes \code{SafeShiny::SafeRenderUI(...)} instead - this does not change
#' what the user sees (Shiny already shows its own local error display for a failed
#' \code{renderUI()}, same as any other render function), it only adds an observability hook and
#' optional timing on top. No \code{onError} is wired here, unlike
#' \code{\link{GenerateScriptCreatingObservers}}'s \code{useSafeShiny} - there's no obvious
#' \code{state$status} bookkeeping to do in response to the icon's own rendering code failing
#' (that would risk a confusing circularity, since the icon IS the status display). Requires the
#' \code{SafeShiny} package to be installed when \code{TRUE}; errors clearly at generation time
#' otherwise rather than silently falling back to \code{FALSE}'s behavior.
#' @param filename a character string path to an R-file where the R-code will be generated. If
#' not specified a tempfile is created.
#'
#' @return a character string - the filepath to the generated R-script (same as filename if this
#' argument was provided).
#' @export
GenerateScriptRenderingIcons <- function(
    spec, prefixGuiId = "", outputObjectName = 'output', stateObjectName = 'state',
    ids = spec[STATUSICON == TRUE, ID],
    useSafeShiny = FALSE,
    filename) {

  if(missing(filename)) {
    filename <- tempfile(pattern = "RenderStatusIcons", fileext = ".R")
  }
  if(!dir.exists(dirname(filename))) {
    dir.create(dirname(filename), recursive = TRUE)
  }

  if(isTRUE(useSafeShiny) && !requireNamespace("SafeShiny", quietly = TRUE)) {
    stop(
      "GenerateScriptRenderingIcons: useSafeShiny = TRUE requires the 'SafeShiny' package ",
      "(https://github.com/pmxlab/SafeShiny) to be installed. Install it (e.g. ",
      "remotes::install_github(\"pmxlab/SafeShiny\")) or call with useSafeShiny = FALSE."
    )
  }

  # Pay attention to the '_' as it is inserted in GetGuiId.
  if(prefixGuiId != "") {
    prefixGuiId <- paste0(prefixGuiId, "_")
  }

  spec <- as.data.table(spec)

  sink(filename)
  cat("# This script is automatically generated by the function GenerateScriptRenderStatusIcons.\n")
  cat("# This script should be sourced via `source('",filename,"', local=TRUE)` from within a\n",
      "# shiny server function or a state environment where the objects ", outputObjectName, " and ",
      stateObjectName, " exist.\n\n", sep = "")
  renderCall <- if(isTRUE(useSafeShiny)) "SafeShiny::SafeRenderUI" else "renderUI"
  labelArg <- if(isTRUE(useSafeShiny)) ', label = "ID icon"' else ""
  for(id in ids) {
    code <- paste0('output[["prefixGuiIdIDicon"]] <- renderCall({\n',
                   '  tags$i(class = stateObj$statusIconClass[["ID"]],\n',
                   '         title = paste0(stateObj$statusTitle[["ID"]], "\n", stateObj$statusText[["ID"]]),\n',
                   '         style = paste0("color:",stateObj$statusIconColor[["ID"]], ";"))\n',
                   ' }labelArg)\n\n', sep="")
    codeToPut <- gsub("prefixGuiId", prefixGuiId, code, fixed = TRUE)
    codeToPut <- gsub('labelArg', labelArg, codeToPut, fixed = TRUE)
    codeToPut <- gsub("ID", id, codeToPut, fixed = TRUE)
    codeToPut <- gsub('stateObj', stateObjectName, codeToPut, fixed = TRUE)
    codeToPut <- gsub('renderCall', renderCall, codeToPut, fixed = TRUE)
    cat(codeToPut)
  }
  # Prevent icons from being suspended when their collapse panel is hidden.
  # Without this, icons only render after the first reactive fires following
  # panel expansion, causing a visible delay when a group is first opened.
  cat("local({\n")
  cat("  iconIds <- c(", paste0('"', paste0(prefixGuiId, ids, "icon"), '"', collapse = ", "), ")\n")
  cat("  for (id in iconIds) outputOptions(", outputObjectName, ", id, suspendWhenHidden = FALSE)\n", sep = "")
  cat("})\n")
  sink()
  
  filename
}

#' Generate an R script creating reactive objects inside the server function for each value in state
#' @param spec parameter specification table.
#' @param stateObjectName a character string indicating the name of the MMVSola state object (default: "state").
#' @param ids a character vector of ids for which reactive objects should be created. Default is all ids in spec.
#' @param useSafeShiny logical, default \code{FALSE}. When \code{FALSE}, generated reactives are
#' plain \code{reactive(...)} calls, unchanged. When \code{TRUE}, each becomes
#' \code{SafeShiny::SafeReactive(...)} (requires SafeShiny >= 0.3.0, see
#' \href{https://github.com/pmxlab/SafeShiny/issues/4}{SafeShiny#4}): an error is recorded as an
#' \code{"ERROR:"} validation note on the affected parameter's \code{state$status} (refreshing its
#' status icon) and then re-raised unchanged, so Shiny's own graceful degradation of the consuming
#' output still applies. Requires the \code{SafeShiny} package when \code{TRUE}; errors clearly at
#' generation time otherwise.
#' @param filename a character string path to an R-file where the R-code will be generated. If
#' not specified a tempfile is created.
#' 
#' @return a character string - the filepath to the generated R-script (same as filename if this 
#' argument was provided).
#' @export
GenerateScriptCreatingReactives <- function(
    spec, stateObjectName = 'state', ids = spec[, unique(ID)], filename,
    useSafeShiny = FALSE) {
  
  if(isTRUE(useSafeShiny) &&
     (!requireNamespace("SafeShiny", quietly = TRUE) ||
      utils::packageVersion("SafeShiny") < "0.3.0")) {
    stop(
      "GenerateScriptCreatingReactives: useSafeShiny = TRUE requires the 'SafeShiny' package ",
      "(>= 0.3.0, for SafeReactive()). Install it (e.g. ",
      "remotes::install_github(\"pmxlab/SafeShiny\")) or call with useSafeShiny = FALSE."
    )
  }
  
  if(missing(filename)) {
    filename <- tempfile(pattern = "CreateReactivesInServer.R", fileext = ".R")
  }
  
  
  spec <- as.data.table(spec)
  
  sink(filename)
  cat("# This script is automatically generated by the function GenerateScriptCreatingReactives.\n")
  cat("# This script should be sourced via `source('",filename,"', local=TRUE)` from within a\n", 
      "# shiny server function where the object ", stateObjectName, " exists.\n\n", sep = "")
  
  code <- if(isTRUE(useSafeShiny)) {
    'ID <- SafeShiny::SafeReactive({Get(stateObj, "ID")}, onError = function(e) {
      shiny::isolate({
        stateObj %>% SetStatus("ID", validationNote = paste0("ERROR: ", conditionMessage(e)))
        stateObj %>% SetInfoIcon("ID")
      })
    }, label = "ID")
    '
  } else {
    'ID <- reactive({Get(stateObj, "ID")})
    '
  }
  
  for(id in spec$ID) {
    codeToPut <- gsub("ID", id, code, fixed = TRUE)
    codeToPut <- gsub('stateObj', stateObjectName, codeToPut, fixed = TRUE)
    cat(codeToPut)
  }
  
  sink()
  
  filename
}

#' Refresh the status icon of an input from its current status and notes
#'
#' Sets the icon class, colour, title and text of the status icon of an input from its source
#' (see [GetStatus()]) and its validation, valid-range, MINNOTE, MAXNOTE and, when the source is a
#' default value, default notes. A note starting with `ERROR:` gives the red icon, `WARN:` the orange
#' one, `OK:` the green one, and a default value without warnings the blue info icon.
#'
#' Call it after [SetStatus()] to make a changed status visible, e.g. in the `onError` handler of an
#' observer that records an `ERROR:` validation note. The generated observers and reactives do this.
#'
#' @param state the state object.
#' @param id character string, the id of an input parameter (a numeric, text, radio, select or
#'   checkbox input with a status icon).
#' @param spec the parameter specification table. Default: `state$spec`.
#' @return No useful value (the value of the last assignment, invisibly). Called for its side effect
#'   of updating `state$statusIconClass[[id]]`, `state$statusIconColor[[id]]`,
#'   `state$statusTitle[[id]]` and `state$statusText[[id]]`.
#' @examples
#' \dontrun{
#'   # in the onError handler of an observer processing the input `HillIN`
#'   state %>% SetStatus("HillIN", validationNote = "ERROR: something went wrong")
#'   state %>% SetInfoIcon("HillIN")
#' }
#' @export
SetInfoIcon <- function(state, id, spec = state$spec) {
  
  type <- state%>%GetType(id)
  status <- state%>%GetStatus(id)
  source <- status$source
  
  # The default note says where a default value comes from. Like the other notes it may start with
  # "WARN:" or "ERROR:" (e.g. no prediction is available), which then also sets the icon.
  defaultNote <- if( startsWith(tolower(source), "default") ) GetDefaultNote(state, id) else NULL
  statusTitle <- if( !is.null(defaultNote) ) {
    gsub(pattern = "^WARN: |^ERROR: ", replacement = "", x = defaultNote)
  } else {
    source
  }
  statusText <- if( type == "numeric input" ) {
    c(GetValidationNote(state = state, id = id), GetValidRangeNote(state, id), GetMinNote(state, id), GetMaxNote(state, id))
  } else {
    GetValidationNote(state = state, id = id)
  }
  
  allNotes <- as.character(c(statusText, defaultNote))
  hasWARN <- isTRUE(any(startsWith(allNotes, "WARN:")))
  hasERROR <- isTRUE(any(startsWith(allNotes, "ERROR:")))
  if(!is.null(statusText)) {
    hasOK <- isTRUE(any(sapply(statusText, startsWith, "OK:")))
    statusText <- gsub(pattern = "^OK: |^WARN: |^ERROR: ", replacement = "", x = statusText)
    statusText <- paste0(na.omit(statusText), collapse = "\n")
  } else {
    hasOK <- FALSE
  }
  
  state$statusTitle[[id]] <- statusTitle
  state$statusText[[id]] <- statusText
  
  if(startsWith(tolower(source), "default") && !hasWARN && !hasERROR) {
    state$statusIconClass[[id]] <- "glyphicon glyphicon-info-sign"
    state$statusIconColor[[id]] <- "#337ab7"
  } else if(hasOK && !hasWARN && !hasERROR) {
    state$statusIconClass[[id]] <- "glyphicon glyphicon-ok-circle"
    state$statusIconColor[[id]] <- "#008000"
  } else if(hasWARN && !hasERROR) {
    state$statusIconClass[[id]] <- "glyphicon glyphicon-exclamation-sign"
    state$statusIconColor[[id]] <- "#ff8533"
  } else if(hasERROR) {
    state$statusIconClass[[id]] <- "glyphicon glyphicon-exclamation-sign"
    state$statusIconColor[[id]] <- "#ff0000"
  } else {
    stop("SetInfoIcon: Case not implemented for id=",id, " source=", source, "; hasOK = ", hasOK, "; hasWARN=", hasWARN, "; hasERROR=", hasERROR, "\n")
  }
}

#' Wrapper of shiny::updateNumericInput that also calls session$setInputs if session is a MockShinySession.
#' @inheritParams shiny::updateNumericInput
#' 
#' @return result of shiny::updateNumericInput.
#' 
#' @details
#' This function is useful for testing shiny applications with shiny::testSever. 
#' @export
UpdateNumericInput <- function(
    session = getDefaultReactiveDomain(),
    inputId,
    label = NULL,
    value = NULL,
    min = NULL,
    max = NULL,
    step = NULL) {
  if(inherits(session, "MockShinySession")) {
    eval(parse(text = paste0("session$setInputs(", inputId, "=", value, ")")))
  }
  updateNumericInput(session = session, inputId = inputId, label = label, value = value, min = min, max = max, step = step)
}

#' Wrapper of shiny::updateTextInput that also calls session$setInputs if session is a MockShinySession.
#' 
#' @inheritParams shiny::updateTextInput
#' @return result of shiny::updateTextInput.
#' 
#' @details
#' This function is useful for testing shiny applications with shiny::testSever.
#' @export
UpdateTextInput <- function(
    session = getDefaultReactiveDomain(),
    inputId,
    label = NULL,
    value = NULL,
    placeholder = NULL) {
  if(inherits(session, "MockShinySession")) {
    eval(parse(text = paste0("session$setInputs(", inputId, "='", value, "')")))
  }
  updateTextInput(session = session, inputId = inputId, label = label, value = value, placeholder = placeholder)
}

#' Wrapper of shiny::updateRadioButtons that also calls session$setInputs if session is a MockShinySession.
#' 
#' @inheritParams shiny::updateRadioButtons
#' @return result of shiny::updateRadioButtons.
#' @details
#' This function is useful for testing shiny applications with shiny::testSever.
#' @export
UpdateRadioButtons <- function(
    session = getDefaultReactiveDomain(), 
    inputId,
    label        = NULL,
    choices      = NULL,
    selected     = NULL,
    inline       = FALSE,
    choiceNames  = NULL, 
    choiceValues = NULL) {
  
  if(inherits(session, "MockShinySession")) {
    eval(parse(text = paste0("session$setInputs(", inputId, "='", selected, "')")))
  }
  updateRadioButtons(session = session, inputId = inputId, label = label, 
                     choices = choices, selected = selected, inline = inline, 
                     choiceNames = choiceNames, choiceValues = choiceValues)
}

#' Wrapper of shiny::updateSelectInput that also calls session$setInputs if session is a MockShinySession.
#'
#' @inheritParams shiny::updateSelectInput
#' @param multiple logical; whether to allow multiple selection.
#' @param selectize logical; whether to use the selectize.js plugin.
#' @param width the width of the input.
#' @param size number of items to show in the selection box.
#' @return result of shiny::updateSelectInput.
#' @details
#' This function is useful for testing shiny applications with shiny::testServer.
#' @export
UpdateSelectInput <- function(
  session = getDefaultReactiveDomain(),
  inputId,
  label = NULL,
  choices = NULL,
  selected = NULL,
  multiple = FALSE,
  selectize = TRUE,
  width = NULL,
  size = NULL
) {
  # For unit testing with MockShinySession
  if(inherits(session, "MockShinySession")) {
    if(!is.null(selected)) {
      eval(parse(text = paste0("session$setInputs(", inputId, "='", selected, "')")))
    }
  }

  updateSelectInput(
    session = session,
    inputId = inputId,
    label = label,
    choices = choices,
    selected = selected#,
    #multiple = multiple,
    #selectize = selectize,
    #width = width
  )
}

#' Wrapper of shiny::updateCheckboxInput that also calls session$setInputs if session is a MockShinySession.
#'
#' @inheritParams shiny::updateCheckboxInput
#' @return result of shiny::updateCheckboxInput.
#' @details
#' This function is useful for testing shiny applications with shiny::testServer.
#' @export
UpdateCheckboxInput <- function(
    session = getDefaultReactiveDomain(),
    inputId,
    label = NULL,
    value = NULL) {
  if(inherits(session, "MockShinySession")) {
    eval(parse(text = paste0("session$setInputs(", inputId, "=", value, ")")))
  }
  updateCheckboxInput(session = session, inputId = inputId, label = label, value = value)
}

#' Get the NA value of the correct type corresponding to id
#' @param state the state object
#' @param id the id of the input
#' @param spec the spec object. Default is state$spec.
#' @param type character string, the TYPE of id in spec. Default is `GetType(id = id, spec = spec)`.
#' This argument only needs to be specified when the caller has already looked up the type, to avoid
#' re-deriving it from spec.
#' @return the NA value of the correct type
#' @export
NAVal <- function(state, id, spec = state$spec, type = GetType(id = id, spec = spec)) {
  NA_values <- list(`text input` = NA_character_,
                    `numeric input` = NA_real_,
                    `numeric constant` = NA_real_,
                    `radio input` = NA_character_,
                    `select input` = NA_character_,
                    `checkbox input` = NA,
                    `action button input` = NULL,
                    `reactive` = NULL)
  if(!type %in% names(NA_values)) {
    stop("NAVal: Unknown NA value for type: ", type)
  }
  NA_values[[type]]
}


#' Get the value for an id averaged from an uploaded Science Cloud file
#' @param state a state object
#' @param id the id of the input parameter 
#' @return the input value
#' @export
GetSCInput <- function(state, id) {
  state$scInput[[id]]
}

#' Set the value for an id averaged from an uploaded Science Cloud file
#' @param state a state object
#' @param id the id of the input parameter
#' @param value the value to set
#' @param flagSynchronous logical indicating if the SCDATA event should be 
#' processed within this function call (TRUE) or if it should be processed when an observer 
#' on GetSCInput(id) is triggered (FALSE). By default this is set to 
#' \code{getOption("MMVshiny.synchSetSCInput", FALSE)}. 
#' Pay attention that setting this argument to TRUE may lead to unexpected behavior if there
#' is an observer on GetSCInput(id). 
#' @export
SetSCInput <- function(state, id, value, flagSynchronous = getOption("MMVshiny.synchSetSCInput", FALSE)) {
  cat2('SetSCInput: id=',id,', value=', value,'\n')
  state$scInput[[id]] <- value
  if(flagSynchronous) {
    ProcessSCInputEvent(s = state, id = id)
  }
}

#' Read value from a Science Cloud input file
#' @param dataSC a data.frame representing the Science Cloud input file. Can be NULL, in which case NAvalue is returned.  
#' @param filter a named list with names corresponding to columns in dataSC and values 
#' representing filter expressions - in these expressions the '$$' is treated as a blank 
#' and is replaced by the columnName. After blank replacement, the filter elements are 
#' combined into one expression using &, i.e. logical AND. If a non NULL exprFilter is specified, 
#' this argument is ignored. 
#' @param exprValue an R expression evaluated within the environment of the filtered data to calculate the final value.
#' @param NAvalue a value to return in case of an error or if the filtering resulted in empty data. 
#' @param exprFilter NULL (default) or character string denoting a filter expression. If not NULL, the filter
#' argument will be ignored. 
#' @return NAvalue in case of empty filtered data or an error during filtering or value evaluation. Otherwise, the result
#' of evaluating exprValue on the filtered data. 
ReadSCInput <- function(dataSC, filter, exprValue, NAvalue = NA_real_, exprFilter = NULL) {
  if(is.null(dataSC)) {
    NAvalue
  } else if(is.data.frame(dataSC)) {
    
    if(is.null(exprFilter)) {
      stopifnot(is.list(filter))
      stopifnot(!is.null(names(filter)))
      stopifnot(isTRUE(all(names(filter) %in% names(dataSC))))
      
      # replace blanks with corresponding column names in filter values. 
      filter2 <- sapply(names(filter), function(columnName) {
        gsub("$$", columnName, filter[[columnName]], fixed = TRUE)
      }, simplify = FALSE, USE.NAMES = TRUE)
      # Combine filter values into one expression, assuming logical AND
      exprFilter <- do.call(paste, c(filter2, list(sep = " & ")))
    }       
    # Convert dataSC to data.table for easier and faster filtering
    dtSC <- as.data.table(dataSC)
    dtSCFiltered <- try(dtSC[eval(parse(text = exprFilter)),], silent = TRUE)
    if(inherits(dtSCFiltered, "try-error")) {
      warning("ReadSCInput: Returning NA_real_ since there was an error while filtering SC data: ", 
              toString(dtSCFiltered), ", exprFilter: ", exprFilter)
      NAvalue
    } else if(nrow(dtSCFiltered) > 0) {
      value <- try(dtSCFiltered[, eval(parse(text = exprValue))], silent = TRUE)
      if(inherits(value, "try-error")) {
        warning("ReadSCInput: Returning NAvalue since there was an error while evaluating the aggregating expression. exprFilter: ", 
                exprFilter, ", exprValue: ", exprValue)
        NAvalue
      } else {
        value
      }
    } else {
      # return NA_real_ if the filtering resulted in 0 records
      NAvalue
    }
  }
}

#' Calculate SCInput values on the base of SC raw data
#' 
#' Applies the SCFILTER and SCVALUE expressions from the input specification in the context
#' of raw SC data uploaded by the user or changed after a data curation event (the user checking
#' or unchecking a row). 
#' 
#' @param state a state object
#' @param ids character vector containing the ids of input parameters for which the 
#' values have to be updated. 
#' @param flagSetEvent logical (default: TRUE) indicating if an SCDATA event should be 
#' fired. Currently, the purpose of this argument is to prevent firing SCDATA events 
#' when loading Science Cloud raw data from a MMVSola report file. 
#' @param flagSynchronous logical indicating if the SCDATA event should be 
#' processed within this function call (TRUE) or if it should be processed when an observer 
#' on GetSCInput(id) is triggered (FALSE). By default this is set to \code{getOption("MMVshiny.synchSetSCInput", FALSE)}. 
#' Pay attention that setting this argument to TRUE may lead to unexpected behavior if there
#' is an observer on GetSCInput(id). This argument is passed to SetSCInput.
#' 
#' @return nothing - this function only has a side-effect, namely calling SetSCInput and SetEvent("SCDATA").
#' @export
CalculateSCInputs <- function(state, ids, flagSetEvent = TRUE, flagSynchronous = getOption("MMVshiny.synchSetSCInput", FALSE)) {
  scRawData <- GetSCRawData(state)
  if(isSCRawData(scRawData)) {
    # Look up SCFILTER/SCVALUE/TYPE for all ids in one indexed batch join instead of
    # re-scanning state$spec for each id inside the loop below.
    scLookup <- state$spec[.(ids), .(SCFILTER, SCVALUE, TYPE), on = "ID"]
    for(i in seq_along(ids)) {
      id <- ids[[i]]
      scExprFilter <- scLookup$SCFILTER[[i]]
      scExprValue <- scLookup$SCVALUE[[i]]
      idType <- scLookup$TYPE[[i]]

      if(!is.na(scExprFilter) && scExprFilter != "") {
        cat2("Calculating SCInput value for ", id, ", based on SC raw data")

        newSCAvgValue <- ReadSCInput(dataSC = scRawData,
                                     exprFilter = paste0("INCLUDE == TRUE & (", scExprFilter, ")"),
                                     exprValue = scExprValue,
                                     NAvalue = NAVal(id = id, spec = state$spec, type = idType))

        currentSCAvgValue <- GetSCInput(state, id)

        currentSource <- GetSource(state, id)
        
        cat2("; current value =", currentSCAvgValue)
        cat2("; new value =", newSCAvgValue)
        cat2("; currentSource =", currentSource)
        cat2("; flagSetEvent =", flagSetEvent)
        cat2("\n")
        
        # We don't want to overwrite a validated value entered by the user with an NA value from Science Cloud.
        # Hence, we don't trigger an event in this case. Note that an NA value from Science Cloud can result from 
        # unchecking a row in the Science Cloud raw data. 
        if( flagSetEvent && !(is.na(newSCAvgValue) && tolower(currentSource) != "science cloud") ) {
          SetEvent(state, id, "SCDATA")
        }
        SetSCInput(state, id, newSCAvgValue, flagSynchronous = flagSynchronous)
        
      } 
    }
  }
}

#' Column names of the Science Cloud input file in the preferred order.
#'
#' @return a character vector of the row Science Cloud column names in the order they
#' should be displayed in the GUI and the report excel sheet "Science Cloud Input"
#' @importFrom tibble tribble
#' @export
SCColumns <- function() {
  d <- data.table::as.data.table(
    tibble::tribble(
                              ~NAME,                ~NAMEWRAPPABLE,        ~TYPE,           ~NAVAL, 
      "INCLUDE"                    , "INCLUDE"                    ,    "logical",           "TRUE",
      "REASON TO EXCLUDE"          , "REASON TO EXCLUDE"          ,  "character",  "NA_character_",
      "COMPOUND_ID"                , "COMPOUND ID"                ,  "character",  "NA_character_",
      "ASSAY_PARAMETER_NAME"       , "ASSAY PARAMETER NAME"       ,  "character",  "NA_character_",
      "ASSAY_PARAMETER_DESCRIPTION", "ASSAY PARAMETER DESCRIPTION",  "character",  "NA_character_",
      "ASSAY_RESULT_TYPE_NAME"     , "ASSAY RESULT TYPE NAME"     ,  "character",  "NA_character_",
      "OPERATOR"                   , "OP"                         ,  "character",  "NA_character_",
      "value"                      , "value"                      ,     "double",       "NA_real_",
      "TEST_UNIT"                  , "TEST UNIT"                  ,  "character",  "NA_character_",
      "ASSAY_RESULT_REGIS_DATE"    , "ASSAY RESULT REGIS DATE"    ,  "character",  "NA_character_",
      "Intercept"                  , "Intercept"                  ,     "double",       "NA_real_",
      "Slope"                      , "Slope"                      ,     "double",       "NA_real_",
      "Lag Phase"                  , "Lag Phase"                  ,     "double",       "NA_real_",
      "Hill slope"                 , "Hill slope"                 ,     "double",       "NA_real_",
      "Dose (uM)"                  , "Dose (uM)"                  ,     "double",       "NA_real_",
      "DOSE"                       , "DOSE"                       ,     "double",       "NA_real_",
      "DOSE_UNIT"                  , "DOSE UNIT"                  ,  "character",  "NA_character_",
      "TIME_POINT"                 , "TIME POINT"                 ,  "character",  "NA_character_",
      "TIME_POINT_UNIT"            , "TIME POINT UNIT"            ,  "character",  "NA_character_",
      "ASSAY_NAME"                 , "ASSAY NAME"                 ,  "character",  "NA_character_",
      "ASSAY_TYPE"                 , "ASSAY TYPE"                 ,  "character",  "NA_character_",
      "TRIVIAL_NAME"               , "TRIVIAL NAME"               ,  "character",  "NA_character_",
      "MOLECULAR_WEIGHT"           , "MOLECULAR WEIGHT"           ,     "double",       "NA_real_",
      "PARAMETERS AFFECTED"        , "PARAMETERS AFFECTED"        ,  "character",             "''",
    )
  )
  d
}

#' Check if a data.frame is a Science Cloud format
#' @param df a data.frame
#' @return TRUE or FALSE
#' @export
isSCRawData <- function(df) {
  isTRUE(is.data.frame(df) && all(SCColumns()$NAME[3:10] %in% names(df)))
}

#' Set Science Cloud data in the state object
#' @param state a state object.
#' @param scRawData a data.frame of data from Science Cloud excel sheet
#' @param flagSetEvent logical (default: TRUE) indicating if an SCDATA event should be 
#' fired. Currently, the purpose of this argument is to prevent firing SCDATA events 
#' when loading Science Cloud raw data from a MMVSola report file. 
#' @param flagSynchronous logical indicating if the SCDATA event should be 
#' processed within this function call (TRUE) or if it should be processed when an observer 
#' on GetSCInput(id) is triggered (FALSE). By default this is set to \code{getOption("MMVshiny.synchSetSCInput", FALSE)}. 
#' Pay attention that setting this argument to TRUE may lead to unexpected behavior if there
#' is an observer on GetSCInput(id). This argument is passed to SetSCInput.
#'
#' @return nothing. This function only has side effects.
#' @export
SetSCRawData <- function(state, scRawData, flagSetEvent = TRUE, flagSynchronous = getOption("MMVshiny.synchSetSCInput", FALSE)) {
  if(is.null(scRawData)) {
    # Reset state scRawData object to NULL
    state$scRawData(NULL)
    
  } else if( isSCRawData(scRawData) ) {
    # Function covnerting x to type unless x is already of this type. 
    # type should be one of logical, character, double
    as <- function(type, x) {
      is.type <- get(paste0("is.", type))
      as.type <- get(paste0("as.", type))
      if(!is.type(x)) {
        cat2("Converting from ", class(x), " to ", type, "\n")
        as.type(x)
      } else {
        x
      }
    }
    
    # Convert columns to the right type
    for(column in SCColumns()$NAME) {
      type <- SCColumns()[NAME == column, TYPE]
      if(column %in% names(scRawData)) {
        scRawData[[column]] <- as(type, scRawData[[column]])
      }
    }
    
    ##Select only one drug (First to appear in science cloud sheet
    scRawData <- subset(scRawData, scRawData$COMPOUND_ID == unique(scRawData$COMPOUND_ID)[1])
    scRawData <- data.table::as.data.table(scRawData)
    
    # If INCLUDE column is present (this is in the case of uploaded an MMVSola report with a Science Cloud File tab), 
    # parse it as logical.
    if( !is.null(scRawData$INCLUDE) ) {
      if(is.character(scRawData$INCLUDE)) {
        scRawData$INCLUDE <- as.logical(scRawData$INCLUDE)
      }
    } 
    
    # Add any missing columns and set values to appropriate NA depending on the column TYPE.
    for(missingCol in setdiff(SCColumns()$NAME, names(scRawData))) {
      scRawData[[missingCol]] <- eval(parse(text = SCColumns()[NAME == missingCol, NAVAL]))
    }
    
    
    # Reorder columns in the prefered order for reporting and display in the MMVSola GUI
    scRawData <- scRawData[, c(intersect(SCColumns()$NAME, names(scRawData)), 
                               setdiff(names(scRawData), SCColumns()$NAME)), 
                           with = FALSE]
    
    # (Re)init columns ID and `PARAMETERS AFFECTED`
    scRawData$ID <- scRawData$`PARAMETERS AFFECTED` <- NULL
    
    # Add the ID column which will contain the parameter ID's affected by each row of the SCRowData
    scRawData[, ID:=list(character(0))]
    for(i in seq_len(nrow(state$spec))) {
      id <- state$spec$ID[i]
      scExprFilter <- state$spec$SCFILTER[i]
      scExprValue <- state$spec$SCVALUE[i]
      cat2("Reading SC input for id", id)
      
      if(!is.na(scExprFilter) && scExprFilter != "") {
        cat2(". ", nrow(scRawData[as.logical(eval(parse(text = scExprFilter)))]), " rows matched the filter expression")
        # add id to the ID column for those rows in scRawData which match the scExprFilter 
        scRawData[as.logical(eval(parse(text = scExprFilter))), ID:=lapply(ID, function(x) c(x,id))]
      } else {
        cat2(". ", "No SC filter expression for this parameter.")
      }
      cat2("\n")
    }
    
    # Add a column to scRawData indicating the GUILABELS of the parameters affected by the values on each row 
    # in the Science Cloud data
    scRawData[, `PARAMETERS AFFECTED`:=sapply(ID, function(ids) paste(GetGuiLabel(state, ids), collapse = "; "), simplify = FALSE)]
    
    # set scRawData in the reactiveVal object of the state
    state$scRawData(scRawData)
    
    # All IDs of parameters which can be calculated based on the Science Cloud data
    idsAffected <- intersect(state$spec$ID, unique(do.call(c, scRawData$ID)))
    CalculateSCInputs(state, idsAffected, flagSetEvent = flagSetEvent, flagSynchronous = flagSynchronous)  
  } else {
    stop("SetSCRawData: Not ScienceCloud data supplied")
  }
}

#' Get the Science Cloud raw data in a state object
#' 
#' @param state a state object.
#' @param copy logical (default FALSE), indicating whether a copy of the reactiveVal data.table should be returned
#' Set to TRUE if you intend to manipulate the SCRawData for displaying purpose, e.g. change column-names to 
#' wrappable strings, etc.
#' 
#' @return a data.table or NULL, if no Science Cloud data has been uploaded
#' @export
GetSCRawData <- function(state, copy=FALSE) {
  dt <- state$scRawData()
  if(is.data.table(dt) && copy) {
    data.table::copy(dt)
  } else {
    dt
  }
}


# -------------------------------------------------------------------------#
# Other helpers ----
# -------------------------------------------------------------------------#

normalize_newlines <- function(dt) {
  char_cols <- names(dt)[sapply(dt, is.character)]
  dt[, (char_cols) := lapply(.SD, function(x)
    gsub("\r\n?", "\n", x)
  ), .SDcols = char_cols]
  dt
}

#' A function which cats depending on \code{getOption("MMVshiny.verbose", FALSE)}
#'
#' @param ... Code which is passed to \code{\link{cat}}
#'
#' @return Nothing, the result is a side-effect: Printing messages
#' @export
cat2 <- function(...) {
  
  if (getOption("MMVshiny.verbose", FALSE)) {
    cat(...)
  } 
  
}


