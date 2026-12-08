# Spec rows of inputs with the expression columns that LoadStateSpecification() would add.
mkInput <- function(id, label = id, val = "1", min = "NA_real_", max = "NA_real_", type = "numeric input",
                    dec = "2", outofbounds = "nearest", radio = NA_character_) {
  data.table::data.table(
    ID = id, TYPE = type, REPORTLABEL = label, GUILABEL = label, UNIT = "d", STATUSICON = FALSE,
    VALEXPR = NA_character_, DEFAULTVALUENOTE = NA_character_, MIN = NA_character_, MINNOTE = NA_character_,
    MAX = NA_character_, MAXNOTE = NA_character_, DECDIGITS = dec, OUTOFBOUNDS = outofbounds,
    RADIOVALUES = radio, SCFILTER = NA_character_, SCVALUE = NA_character_,
    ExprVAL = val, ExprDEFNOTE = "NA_character_", ExprMIN = min,
    ExprMINNOTE = "NA_character_", ExprMAX = max, ExprMAXNOTE = "NA_character_")
}

# Generated observers of the given types for a spec
mkObservers <- function(spec, types = c("resetCount", "default", "min", "max")) {
  GenerateScriptCreatingObservers(spec, stateObjectName = "MYSTATE", observerTypes = types,
                                  filename = tempfile(fileext = ".R"))
}
