# MMVshiny 1.10.0

* Global state (#38): inputs that are not specific to a compound or scenario (e.g. a coverage period or a number of doses shared by all compounds, a threshold used to colour all plots) can now be specified in a separate *global spec* and handled by a state of their own, with default expressions (also reactive ones), `MIN`/`MAX`, source, reset, status icon, generated observers and report restore, like any other state. Fully backward compatible: every new argument defaults to the old behaviour, and apps that do not use the feature (MMVSola, MMVFree, MMVSimLAI, ...) are unaffected.
  * `LoadStateSpecification(filename, sheet = 1L, globalSheet = NULL)`: reads any sheet of the workbook (the global spec is typically a second sheet, `"Global"`); `globalSheet` names the sheet holding the global spec, against which `GetGlobal()` ids are checked.
  * `GetGlobal(id)` in the expression columns (`VALEXPR`, `DEFAULTVALUENOTE`, `MIN`, `MINNOTE`, `MAX`, `MAXNOTE`) of an ordinary spec refers to an input of the global state, as `Get(id)` refers to an input of the same state. It is resolved against the new `InitState(globalState = )` argument, which is also available as `globalState` to the `scriptsToSource` and to listObjects-based code (`state$globalState`). Creating a state from a spec using `GetGlobal()` without `globalState` is an error. A global spec cannot use `GetGlobal()`.
  * Snapshots work with `GetGlobal()` (#41): `BuildStateSnapshot(..., globalState = )` builds the snapshot against the global state (only read, in `isolate()`), and `InitState(seed = TRUE, globalState = )` passes it on. The cache key includes the global spec and the validated values and sources of the global inputs, so a snapshot is used only for a state created with the same global values and one more snapshot is built for each set of global values met (e.g. the defaults, a report's values); a global change after seeding is handled by the `SkipSeededRun()` guards. Without `globalState`, a spec using `GetGlobal()` still gets no snapshot (`NULL` with a message).
  * New `SetReportInputs(state, table, ...)`: applies the rows of a report table (Parameter, Value, Source) to the matching inputs of a state, typically the global state when a report is uploaded. Rows are matched through `REPORTLABEL`, values go through the normal validation, rows with source "Default value" are skipped so that default expressions stay live, unknown rows are ignored; by default (`revertOthers = TRUE`) inputs that the table does not apply go back to their default, so that consecutive uploads replace each other instead of mixing (a value set by the first report with source "Default value" in the second is not kept), and a value rejected or clamped by limits that depend on other rows of the table is applied again, so the result does not depend on the order of the rows; returns a table of what was applied, skipped, ignored or rejected.
  * Fix (#40): when the limits of an input change because another input changed, the re-validated value (e.g. clamped to the new `MAX`) is now also written to the displayed value, so the GUI field shows the value the model uses. Before, only the validated value and the status icon were updated, and a user entry equal to the stale displayed value was ignored. This affects every app with limits that depend on other inputs: after the other input changes, an out-of-range value is rewritten in the field according to its `OUTOFBOUNDS` policy (`keep with error` leaves it unchanged).
  * The demo app has two global inputs (sheet `Global`, an input using `GetGlobal()`, and a button applying a table with `SetReportInputs()`); the vignette has a new section "Global inputs, shared by all states".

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
