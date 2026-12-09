# MMVshiny 1.10.1

* Security bug-fix: values read from a report table by `SetReportInputs()` are parsed by the type of the input. Wording of the 1.10.0 notes, the documentation and a test name made neutral (#42).

# MMVshiny 1.10.0

* Global inputs (#38): inputs that are not specific to a compound or scenario (a coverage period, a threshold used to colour all plots) can be specified in a second sheet of the spec workbook and handled by a state of their own, created from it with the same functions as an ordinary state (default expressions, `MIN`/`MAX`, source, reset, status icon, generated observers). There is no new machinery in the package for this; the pattern, shown in the demo app and the vignette, is the one MMVSola uses for the active compound: a `reactiveVal` holds the active global state, a `reactive()` is the pointer to it, the generated GUI observers and icon renderers use the pointer (`stateObjectName = "globalState()"`), and the pointer is passed to the ordinary states in `listObjects` so that their spec expressions can use `state$globalState()$<ID>()`. Loading a report creates a new global state, applies the report table to it and points the `reactiveVal` to it, so existing states follow without being recreated.
  * `LoadStateSpecification(filename, sheet = 1L)`: new argument `sheet` to read the global sheet (a name or a number). Without it the first sheet is read as before.
  * New `SetReportInputs(state, table, labelCol, inputtedCol, validatedCol, sourceCol, labelMap, flagSynchronous, stopOnError)`: applies the rows of a table of a report to the matching inputs of a state, as the loops in the upload code of the apps do (inputted value, else validated value, with the source of the row; the normal validation). Differences from the hand-written loops: the values of a table are parsed by the type of the input (security bug-fix); a row that fails is rejected and reported in the returned table (`stopOnError = TRUE` raises it as the loops do); the labels are matched once, not once per row. It gives the same state as the loop (tested against a copy of it).
* Fix (#40): when the limits of an input change because another input changed, the re-validated value (e.g. clamped to the new `MAX`) is now also written to the displayed value, so the GUI field shows the value the model uses. Before, only the validated value and the status icon were updated, and a user entry equal to the stale displayed value was ignored. This affects every app with limits that depend on other inputs: after the other input changes, an out-of-range value is rewritten in the field according to its `OUTOFBOUNDS` policy (`keep with error` leaves it unchanged).
* The demo app has two global inputs (sheet `Global`), an input whose default and limit use them, and a button that loads a table of global inputs into a new global state; the vignette has a new section "Global inputs, shared by all states".

# MMVshiny 1.9.1

* Fix (#36): `SetInfoIcon()` is now exported. The generated `onError` handlers (observers, reactives) and apps call it, but it was internal, so the call failed with "could not find function" after `SetStatus()` had recorded the error, and the status icon was never refreshed. Documented, with a test that it is exported and callable unqualified.
* Fix (#35): `GetMinNote()` without a `state` read the `MIN` column instead of `MINNOTE` and returned `NA_real_` instead of `NA_character_` when there was no value. It now reads `MINNOTE`, like `GetMaxNote()`.

# MMVshiny 1.9.0

* Status icon for default notes (#33): when the source of an input is "Default value", a `WARN:` or `ERROR:` prefix in its default note (`DEFAULTVALUENOTE`) now gives the orange or red status icon, like the validation, valid-range, `MINNOTE` and `MAXNOTE` notes, and the prefix is removed from the tooltip title. Notes without a prefix behave as before (blue info icon). Lets an app say, in the default note, that a default could not be predicted (MMVSola#249) instead of misusing `MINNOTE`.

# MMVshiny 1.8.1

* Fix (#31): a radio input needed two clicks to take effect. `GenerateJavaScriptEventHandlers()` bound radio inputs to the native `click` event, which fires before Shiny has received the new value, so `ProcessGuiInputEvent()` read the previous `input$<ID>`: the first click was ignored and the radio could snap back to its old option. Radio inputs are now bound to `change`, like select and checkbox inputs. Regenerate the JS handlers (they are regenerated at app start). The demo app gains a radio input (`Intake`).

# MMVshiny 1.8.0

* Optional synchronous displayed update (#22): `SetDisplayed()` gains the argument `synchronous` (default `isTRUE(state$synchronousDisplayed)`, i.e. `FALSE`, so nothing changes for existing apps). If `TRUE`, the displayed value and its colour are pushed to the browser right in `SetDisplayed()` (`js$backgroundCol()`, `js$fontCol()`, `update*Input()`), instead of by the per-id `displayed` observer that reacts to the `DISPLAYED` event. `state$displayed` is still written; in this mode generate the observer scripts without the `displayed` observers (`GenerateScriptCreatingObservers()`), or the push happens twice. Trade-offs: several writes before one flush are all pushed (the observer coalesces them), an unchanged value is pushed again, and a change of source without a `SetDisplayed()` call does not repaint the colour. The push code of `ProcessDisplayedChangedEvent()` moved to the internal `PushDisplayed()`. The observer mode (the default) is the more generally usable one, at a small overhead: apps like MMVSola, where several states share the same GUI inputs and one active state controls them at a time, cannot easily use the synchronous mode, because `SetDisplayed()` is also called on non-active states (e.g. fresh states created while processing an uploaded file) and a direct push would overwrite the inputs of the active state, and repainting the inputs when the active state changes is not clearly feasible.

# MMVshiny 1.7.0

* Persistent snapshot cache (#29): `BuildStateSnapshot()` now also stores each snapshot as an RDS file named after the cache key, by default in a self-ignoring folder `.MMVshiny-cache` in the working directory, i.e. the deployed app's home folder (option `MMVshiny.snapshotCacheDir`, `FALSE` disables), so each deployed copy of an app has its own cache and a new deployment starts with an empty one, and loads it when the in-memory cache has no snapshot. A new R process (app-process restart, server reboot) therefore starts without rebuilding the snapshot; a deployment that changes the spec, scripts, `listObjects` values or package versions changes the key and builds a new one. Files unused for 30 days (option `MMVshiny.snapshotMaxAgeDays`) are pruned on write; corrupt files and unwritable directories are ignored. Writes are atomic. `ClearStateSnapshotCache()` gains `disk = TRUE`. No change needed in apps using `seed = TRUE`.
* Fix (#27): `BuildStateSnapshot()` / `InitState(seed = TRUE)` no longer hash session- or process-specific `listObjects` (e.g. shiny's `input`, whose digest differs in every session, or Java references such as a SMILES parser) into the snapshot cache key. Only the names of `listObjects` and the values of plain-data elements (NULL, atomic vectors, lists and data frames of those) enter the key; the other objects are supplied live to every state by `InitState()` and never stored in a snapshot. A snapshot built at startup with surrogates for such objects is now found by `InitState(seed = TRUE)` in every session. The key also no longer depends on the row order of the spec: `InitState()` sorts the spec by ID, so the spec passed to `InitState(seed = TRUE)` in a session differed in row order from the one used for `BuildStateSnapshot()` at startup and the snapshot was built a second time. Existing snapshot keys change, so caches are simply rebuilt.

# MMVshiny 1.6.1

* Fix (#24): with `GenerateScriptCreatingObservers(seedable = TRUE)`, the default/min/max observers of a seeded state skipped their first run unconditionally (`ignoreInit`), losing any change made to the state between `InitState(seed = TRUE)` and the first flush (e.g. uploading a Science Cloud file left predicted values N/A and the prediction plot empty). The handlers are now guarded by the new `SkipSeededRun()`, which skips the first run only if the event value equals the snapshot value; resetCount observers always run. The skip additionally requires the id's validated value, source and event to be unchanged since seeding (a report upload sets `validated = NA` with source "Default value", which the first run repairs). Regenerate the observer scripts (they are regenerated at app start).

# MMVshiny 1.6.0

* Seeded initial state (#21): `BuildStateSnapshot()` settles one live state per R process and caches a snapshot of the initialised values (validated, displayed, status, icon, event, resetCount, plus default/min/max for comparison), keyed by the spec, the generated scripts and the package versions. `InitState(seed = TRUE)` writes that snapshot into new states before their observers are created, and `GenerateScriptCreatingObservers(seedable = TRUE)` creates the resetCount/default/min/max observers with `ignoreInit` for seeded states. Falls back to the live path if no snapshot can be built. New helpers `ExtractStateSnapshot()` and `ClearStateSnapshotCache()`. Snapshot build and seeding are labelled SafeShiny reactives (`seedState`) when SafeShiny is installed.

# MMVshiny 1.5.0

* New `GetStateStatus(state, ids = NULL)`: rolls up the per-parameter `state$status` into a state-level worst-of severity (`OK` < `WARN` < `ERROR`), a source mix (default / data / user / mixed, `hasUserOverride`) a per-id `details` table, and the list of user-overwritten parameters (`overriddenIds`, `overrides` with current and default value) (#9).

# MMVshiny 1.4.1

* With `useSafeShiny = TRUE`, the generated observers, reactives and status icons now pass an explicit `label` (e.g. `reset <ID>`, `<ID>`, `<ID> icon`), so SafeShiny's timing output and flame chart are readable (#18).

# MMVshiny 1.2.0

* Added `checkbox input` TYPE: renders as `checkboxInput()`, wired as a reactive, and
  supported throughout `InitState()`, `Reset()`, `Get()`, `ValidateValue()`,
  `CreateUIInput()`, `GenerateJavaScriptEventHandlers()`, and
  `GenerateScriptCreatingObservers()`.
* Added `UpdateCheckboxInput()`: mirrors the existing `UpdateSelectInput()` pattern and
  handles `MockShinySession` correctly in tests.
* Added `DemoApp()`: runs the bundled demo app from `inst/extdata/MMVshinyDemo.zip`.
* Declared missing `Imports` entries: `R.utils`, `shinyjs`, `tibble`, `magrittr`.
* Fixed Roxygen2 `@param` documentation for `InitState()`, `GetValidationNote()`,
  `ValidateValue()`, `GetGuiLabel()`, `GetReportLabel()`, `GenerateScriptRenderingIcons()`,
  `GenerateScriptCreatingReactives()`, and `UpdateSelectInput()`.
* Suppress status icons when their collapse panel is hidden via `outputOptions(suspendWhenHidden = FALSE)`.
