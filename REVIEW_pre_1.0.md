# r2slides — pre-1.0 / CRAN API review

Reviewed at commit `37061e3` (version 0.0.9076). I read every file in `R/`, the articles, and the test setup. Claims marked **[verified]** were checked by running code in R 4.6.2 with S7 1.0.1, flextable 0.10.5, officer 0.7.9 and gargle 1.7.0.

---

## 0. TL;DR: the decisions to make before 1.0

1. **Shrink the export list by about 35%.** ~95 symbols are exported now. Many are internals (`create_styling_request`, `get_safe_length`, `get_page_elements`, `get_all_elements`, the `*_element` class constructors, `define_relative_transformation_function`, `match_by_type_and_position`, `in_qualtrics_title`, …). Anything exported at 1.0 is a promise you have to keep.
2. **Make every `add_*()` call send one atomic `batchUpdate`.** Today one `add_table()` sends up to 6 batchUpdates, `"replace"` deletes in separate calls *before* the create, and z-order is another call. A failure part-way leaves a half-built table or a deleted element with nothing in its place.
3. **Resolve positions lazily against the real slide.** Positions are hard-coded to a 10 × 5.625 in page, and the `in_*()` presets are tuned to one specific template. Have positions resolve against the presentation's `pageSize` and placeholders at add time, the way officer's `ph_location_*()` does. That also removes the `convert_slide_size` / `slide_size_old` / `slide_size` arguments everywhere.
4. **Fix rotation.** r2slides writes `translateX/Y = left/top`, which rotates about the top-left corner. The docs, `bounding_box()` and `plot()` all assume rotation about the centre. Reading a rotated element back can also *error*, because the corner can be negative and `slide_position` rejects `top < 0`. **[verified]**
5. **Replace position-matching idempotency with keys.** `replacement_strategy` finds "the same element" by type and centre-point tolerance. Instead, let users name elements (`key = "q4_chart"`), derive the objectId or alt-text tag from the key, and replace by key. It is deterministic and survives layout changes.
6. **Add template filling.** `replaceAllText` and `replaceAllShapesWithImage` / `replaceAllShapesWithSheetsChart` are how most people automate Slides, and r2slides has none of them.
7. **Auth.** The bundled OAuth client is "whitelisted" (testing mode) and asks for the full `drive` scope, which is a *restricted* scope (Google requires a paid security assessment to verify it). CRAN users won't be able to sign in. Ship the gargle-standard auth set (`*_auth_configure`, `*_oauth_client`, `*_has_token`, `*_token`, `*_user`, a `path =` argument for service accounts) and narrow the scopes.
8. **Officer interop.** Accept `fp_text`, `fpar`/`ftext`, `block_list`, `unordered_list`, `external_img` and `ph_location()`. Add `as_pptx()` / `from_pptx()` (Drive export/import) so officer pipelines and r2slides connect.
9. **Settle naming.** Use snake_case `is_*()` everywhere, put `slide` first in every `add_*()` (`add_linked_chart()` has the chart first), and use PowerPoint's z-order verbs (`bring_to_front`, `bring_forward`, `send_backward`, `send_to_back`).
10. **Remove half-features.** The ledger (`add_to_ledger`, `$get_elements()`, `refresh_ledger` is a stub), the `spreadsheet` R6 class plus "active spreadsheet", `in_qualtrics_title()`, and `test_rsp` (≈1.7 MB of unused data in `sysdata.rda`).

---

## 1. Bugs found while reading (fix before release regardless of API decisions)

| # | Where | Problem |
|---|---|---|
| B1 | `slide_position` + all `add_*` | `translateX/Y = left/top` with a rotation matrix rotates about the top-left, not the centre as documented. Example: a 4×2 in box at (1,1) rotated 45° needs `translate = (2.293, -0.121)`; r2slides sends `(1, 1)`. `bounding_box()` and `plot()` assume centre rotation, so they disagree with what lands on the slide. **[verified]** |
| B2 | `position_from_raw()` / `get_position()` | Reads `top = translateY`. For any element rotated in the Slides UI near the top edge, `translateY < 0`, and `slide_position()` rejects negative `top`, so `get_position()` errors. Off-slide (bleed) placement is legal in Slides; drop the `>= 0` validators. |
| B3 | `get_elements.R::element_position()` vs `parse_element.R::position_from_raw()` | Two parsers with different maths (one uses `sqrt(scaleX²+shearY²)`, the other `scaleX` alone plus `asin(shearY)`), plus `max(0, …)` clamping and `tryCatch(→ NULL)` that silently drops elements from `within =` filters. Keep one. |
| B4 | `slide_position`, `text_style`, etc. | Properties typed `class_double` reject integers: `slide_position(top = 1L, …)` and `text_style(font_size = 12L)` error, as does any value from `seq_len()` / `nrow()`. Use `class_numeric` and coerce. **[verified]** |
| B5 | `build_text_request_items()`, `create_table_requests()`, `retry_query()` | Call `sample()` / `runif()`, which **advances the user's RNG stream**. `set.seed(1); add_text(...); runif(1)` gives a different number than without the `add_text()`. For analysts that is a reproducibility bug. Generate IDs without R's RNG, or use `withr::with_preserve_seed()`. **[verified]** |
| B6 | `presentation$get_page_raw()` | The 15 s TTL cache is **not invalidated by r2slides' own writes**, so `add_text(s, …); get_elements(s)` within 15 s returns the pre-write slide. Invalidate the slide (and presentation) cache after every batchUpdate. |
| B7 | `slide` class validator | Uses `glue::glue()`, but glue is not in Imports. R CMD check *doesn't* catch it, because the call is inside an S7 validator closure that codetools never inspects. It only works because stringr happens to depend on glue. Use `cli::format_inline()` or `sprintf()`. **[verified: check passes despite it]** |
| B8 | `presentation$initialize`, `spreadsheet$initialize`, `on_slide_url()` | `readline()` prompts. When non-interactive (Rscript, knitr, CI), `readline()` returns `""` immediately, so a second `new_presentation()` silently **does not** become active, and later calls target the old deck. Just switch, with a message. |
| B9 | `presentation$delete()` / `$copy()` / `resolve_presentation_id()` | `exists(".auth", envir = .GlobalEnv)` and `.auth$credentials` (the field is `cred`) are dead code. `$delete()` documents a `permanent` argument that doesn't exist. |
| B10 | `resolve_presentation_id()` | Fetches the whole presentation just to test whether the string is an ID, then `open_existing()` fetches it again. It also swallows **every** error (403, network, 429) and falls back to a Drive *name* search, which gives misleading "No presentation found with name …" errors. |
| B11 | `relative_position()` | Drops `rotation` and the slide size of its input. |
| B12 | `plot(<slide_position>)` | `rep_len(colors, all_positions)` should be `rep_len(colors, length(all_positions))`, so it errors with more than 8 positions. |
| B13 | `create_styling_request()` | Indices use `nchar()` (code points), but the Slides API indexes in **UTF-16 code units**. Any astral character (most emoji, some CJK) before a styled range shifts the style. The ▲/▼ used in the vignette are BMP characters, so the example works by luck. |
| B14 | `add_table()` | Cell background and vertical alignment are only sent when the cell has text (`if (has_text && …)`), so empty shaded cells lose their fill. Footer rows of a flextable are ignored. Rich chunks (bold *part* of a cell) are pasted into one run, losing per-chunk formatting. |
| B15 | `get_text()` | Only works for `TEXT_BOX` shapes. Placeholders and rectangles with text are `shape_element`s and error. Dispatch on "has `shape$text`" instead. |
| B16 | `query()` docs | Documents backoff as `min(base^attempt, 60) + runif` while the code does `min(base^attempt, 120) + 5 + runif`. The first retry waits ~8 s. |
| B17 | `r2slides_auth()` | `check_is_service_account(hint = "r2slides_auth_configure")` points at a function that doesn't exist. |
| B18 | `new_slide()` | Docs say the default layout is `"TITLE_AND_BODY"`, but the code uses `"BLANK"`. It returns `NULL` (the `# TODO: REturn slide_id object` is still there). |
| B19 | `in_qualtrics_title()` | Width 10.5 in on a 10 in slide. The `revision` argument is unused. |
| B20 | `slide@slide_hash` / `==` | `==` on slides compares *content hashes* and does a network fetch. Two different slides with identical content are `==`. Surprising semantics for an operator; make it a named function (`slides_identical()`) or compare IDs. Also `elements_raw` is declared `class_character` but returns a list. |
| B21 | `visualize_color` | The generic is created as `new_generic("visualize", …)`, so the generic's name doesn't match the exported symbol. |

---

## 2. Architecture

### 2.1 Object model

Current mix: R6 (`presentation`, `spreadsheet`), S7 (`slide`, `element` + 5 subclasses, `slide_position`, `text_style`, `style_rule`, `r2s_color` + 2, `sht_id`, `chart_id`, `r2slides_table`, `table_cell`, `cell_style`), and S3 (the `as_sheets_id` method). That's defensible if you draw the line deliberately:

* **R6 for the one stateful handle**: `presentation` (cache, revision, active flag). Make `title`, `presentation_id`, `page_size`, `revision_id`, `masters` and `layouts` **active bindings** (read-only). Today users can assign `ps$presentation_id <- "x"` and corrupt the handle.
* **S7 for immutable value objects**: positions, styles, colours, sheet/chart refs.
* **`slide` and `element` are references, not values.** That's fine, but:
  * `element` stores both `presentation` and `slide`, and `slide` already holds `presentation`. Drop the duplicate.
  * The S7 validator on `slide` triggers a presentation refresh (`get_slide_ids()`) on **every construction**, including inside `on_slide_with_notes()` loops. Validate in the `on_slide_*()` helpers, not the class.
  * Don't make network calls from property getters (`elements_raw`, `slide_hash`). Hidden I/O in `@` access is surprising, and `str()` / `print()` on the object can hit the API. Use functions (`slide_raw(slide)`).
* **Drop the `spreadsheet` R6 class and the "active spreadsheet".** It duplicates googlesheets4 with a weaker version (no sheet ops, no reading). `write_gs()` already accepts anything `as_sheets_id()` accepts. Keep a value-type `sheets_chart` reference (see §3.6).
* **Drop the ledger.** It only records elements created in this R session, can't detect deletions (`refresh_ledger()` returns `NULL`), and `presentation$get_elements()` clashes with the exported `get_elements()`, which does something different. Keys (§2.4) replace the use case.

### 2.2 Requests: one atomic batch per user action

Slides `batchUpdate` is **atomic**: if any request fails, none are applied. Requests run in order, and **client-supplied objectIds can be referenced by later requests in the same batch**. That lets every r2slides verb be one round-trip and all-or-nothing:

```
add_text(..., replace) =  [deleteObject(old)] + createShape + insertText + updateTextStyle* + updateParagraphStyle* + [updatePageElementsZOrder] + [updatePageElementAltText]
add_table              =  createTable + updateTableColumnProperties* + insertText* + styles* + mergeTableCells* + updateTableBorderProperties* + updateTableRowProperties*
add_linked_chart       =  createSheetsChart(objectId = <ours>) + [zorder]
```

Today:

* `add_table()` makes **6** calls, `add_text(order = "back")` 2, and `replace` 1 extra per matched element (via `purrr::walk`, despite the comment saying "one batch") plus a `pages.get`.
* A failure between the delete and the create loses the user's existing element.
* The write quota is per-request (60 write requests/min/user by default), so cutting round-trips directly reduces the 429s that `retry_query()` exists to absorb.

Suggested internal shape (no new exports needed for 1.0):

```r
# every add_* builds a list of request objects, then:
send_batch(presentation, requests)   # one query(), invalidates caches, returns replies
```

Later, if you want multi-call batching, add an explicit scope (`with_batch(ps, { ... })`) rather than the old global lazy mode you removed in bbf23cb. Global lazy mode makes errors appear far from their cause, which is probably why you dropped it.

### 2.3 Reads: fields masks and cache invalidation

* `slides.presentations.get` with no `fields` returns *everything*: every slide's full element tree, masters and layouts. For a 60-slide deck that's megabytes, and it runs on every `refresh_internal()` (15 s TTL), i.e. on most `on_slide_*()` calls. Use a fields mask for the index refresh, for example `presentationId,title,revisionId,locale,pageSize,slides(objectId,slideProperties(layoutObjectId,notesPage(notesProperties,pageElements(objectId,shape/text/textElements/textRun/content))))`, and fetch full page trees only through `pages.get`.
* Use `revisionId` as the cache key rather than wall-clock TTL. After a write, the response doesn't include the new revision, so drop the cache. Before a read, if you hold a revisionId from your last fetch, you know whether you're current. Optionally expose `writeControl = list(requiredRevisionId = ...)` for safe concurrent use.
* Stop printing `✔ Refreshed presentation …` on every internal refresh. Gate chatter behind an option, as googledrive does (`options(r2slides_quiet = TRUE)` plus a `local_r2slides_quiet()` helper).

### 2.4 Identity, idempotency and "replacement strategy"

The geometry-matching approach (`match_by_type_and_position(tolerance = 0.05)`) is clever but fragile:

* Moving a position by 0.06 in creates a duplicate.
* Two matches → warning and *no* replace → duplicate.
* It needs a `pages.get` before every add.
* Its type detection (`detect_element_type`) is a third, different classifier from `element_class_for()`.

**Recommended:** an optional `key` argument on every `add_*()`.

* Write the key into the element's alt-text title (`updatePageElementAltText` → `title`, or `description = "r2slides:key=q4_chart"`). Google's docs warn that object IDs are not stable across UI edits, and IDs can't be chosen for elements users create by hand. Alt text survives both.
* `replacement_strategy` then becomes simple and deterministic: if an element with this key exists on the slide → replace / skip / add.
* `get_element(slide, key = "q4_chart")` lets you round-trip.
* Keep geometry matching as a fallback `match = "position"`, but make key matching the default once a key is given.
* Move the strategy itself from an **environment variable** (`Sys.setenv(r2slides_replacement_strategy=)`) to an option (`options(r2slides.replace = "replace")`), with `local_*()`/`with_*()` helpers. Env vars leak into child processes and are an odd choice for R session state.

### 2.5 Positions: lazy resolution

Today a position is an absolute box in inches plus an assumed slide size (default 10 × 5.625). The presets (`in_top_left()` = top 1.48, left 0.12, 3.2 × 1.8) are template-specific magic numbers, and converting between slide sizes requires threading three arguments through every preset.

Proposal: two kinds of position, both accepted anywhere a position is accepted.

* **`slide_position`** (absolute, unchanged semantics apart from the B1 rotation fix): `slide_position(left, top, width, height, rotation = 0, units = "in")`. Note the argument order: officer's `ph_location()` is `left, top, width, height`, and so is almost every graphics API. The major version is the time to switch.
* **Deferred locations** that resolve at add time against the actual slide:
  * `in_grid(row, col, nrow = 2, ncol = 3, margin = 0.25, gutter = 0.1)`: replaces `in_top_left()` and the other five presets generically.
  * `in_full_slide(margin = 0)`.
  * `in_placeholder(type = "TITLE", index = 1)` and `in_placeholder(label = ...)`: the officer `ph_location_type()` / `ph_location_label()` analogue. It reads the slide's placeholders (or its layout's) from the page tree. This is the biggest usability win for template-based decks.
  * `in_element(element)` / `like(element)`: the "fuzzy positioning" from your NEWS entry, made first-class.
  * Transformations that compose: `in_grid(1, 1) |> nudge(right = 0.5) |> resize(width = \(w) min(w, 5))`. These replace `relative_position()` + `define_relative_transformation_function()`; a closure is already a reusable transformation, so the `define_…` helper adds nothing.
* Remove `convert_slide_size` / `slide_size_old` / `slide_size` from the presets. A relative preset adapts to any page size automatically, and a one-off `rescale(pos, from = c(13.33, 7.5))` covers PowerPoint conversion.
* Drop `+` on positions (it adds to width *and* height, which nobody would guess), or define it explicitly via `resize()`.

### 2.6 Text styling

`text_style()` is good: flat, tidy argument names, composable with `combine_style()`. Notes:

* `+` on `text_style` **errors** on conflicting fields (`error_on_contradiction = TRUE`), while `combine_style()` defaults to "first wins". Pick one mental model; ggplot-style "right side overrides" is what users expect from `+`.
* `baseline_offset` is documented as "numeric in points" but is `"SUPERSCRIPT"`/`"SUBSCRIPT"`. Consider `vertical_align = c("baseline", "superscript", "subscript")` to match officer's `fp_text(vertical.align =)`.
* Missing: weighted fonts (`weightedFontFamily`), links to other slides (`link = slide`), and paragraph bullets (`createParagraphBullets`).
* `alignment` values are API enums (`"START"`, `"END"`). Accept `"left"`/`"center"`/`"right"`/`"justify"` as well, matching officer/flextable, and map them.

`style_rule()` is the most original part of the package, but it is a small DSL with a lot of NSE:

* `c()`/`list()` unwrapping of `when`, quosures evaluated in a hand-built mask, and lambdas returning either a logical or a length-2 index.
* A selector can only return **one** range, so "bold every occurrence of 'Q4'" is impossible.

Suggestions:

* Let selectors return a two-column matrix of ranges (the shape of `stringr::str_locate_all()`), with `TRUE` meaning "whole text" kept as sugar.
* Support **runs** as the primary input for partial formatting. `add_text(slide, c(run("▲5.4%", up_style), run(" vs. last year")))`, or an officer `fpar(ftext(...), ftext(...))` (§4), is simpler than a selector when you already know the pieces. Most users will reach for that first, and `style_rule` stays for the data-driven case.
* Rename `str_before()` / `str_after()` / `str_matches()`. The `str_` prefix is stringr's namespace by convention and invites collisions. Something like `select_before()`, `select_after()`, `select_pattern()` (or `range_*()`) also signals that they return ranges.

### 2.7 Tables

* `as_r2slides_table()` only has a flextable method, so **you can't `add_table(slide, mtcars)`**. Add a `data.frame` method (header row from names, optional `text_style` for header/body) and probably a `gt_tbl` method (`gt::extract_body()` / `gt::extract_cells()` are exported).
* The flextable method reads private internals (`x$body$styles$text$bold$data`, `x$body$spans$rows`, …). flextable **exports** `information_data_chunk()`, `information_data_cell()` and `information_data_paragraph()`, which return exactly this as tidy data frames. That includes per-*chunk* text formatting (fixing the rich-text loss in B14) and URLs. **[verified in flextable 0.10.5]** The flextable author says these are exported "to help other packages" and that their structure may still change. So pin a minimum flextable version and test against flextable's dev version in CI. That is still much safer than private slots. Spans aren't in those outputs, so `x$body$spans` stays the one internal you read.
* Precedent: the CRAN package **ladder** (0.0.3) already converts flextables into native Slides tables. Worth reading for edge cases, and worth mentioning in your docs as related work.
* The data structure (an S7 `r2slides_table` holding a list of S7 `table_cell`s, each with an S7 `cell_style`) costs three validated S7 objects per cell; a 200 × 10 table is ~6000 objects. A tidy representation is lighter and maps 1:1 onto `information_data_*()`. For example, a cells tibble (`row`, `col`, `text`, `row_span`, `col_span`, `bg`, `v_align`, …) plus a chunks tibble (`row`, `col`, `chunk`, `txt`, style columns).
* Border width conversion `raw_width / 1.33 * 914400 / 72` has an unexplained `1.33` (px → pt?). Flextable widths are already in points.

### 2.8 Images

* `fit = "fill"` (the default) **stretches** non-ggplot images to the box. For a photo or logo that's rarely what anyone wants. Suggested `fit = c("contain", "cover", "stretch", "natural")` with `"contain"` the default. For ggplot, `"stretch"` just means "render at the box size", which is fine.
* The upload path (Drive upload → `anyone` reader permission → `uc?export=view` URL → createImage → delete) is the standard workaround. But:
  * Many Workspace domains **forbid "anyone with the link" sharing**, so `add_image()` will fail for enterprise users. Detect that 403 and give a clear message.
  * The `uc?export=view` link isn't a documented API and has changed behaviour before. Google's own suggestion for createImage is a short-lived signed URL (e.g. Cloud Storage). Slides fetches the image once and stores a copy, so revoking the permission right after insertion (as you do) is safe.
  * Use `googledrive::drive_share_anyone()` rather than a hand-built gargle request.
* Accept more inputs through an extensible generic, e.g. `as_image_file(x, width, height, ...)`, with methods for `gg` (including patchwork), `grob`/`gtable`, `recordedplot`, `magick-image`, `gt_tbl` (`gt::gtsave`), `flextable` (`save_as_image`), `officer::external_img` and character path/URL. Other packages can then add methods.
* Add `alt_text =` (`updatePageElementAltText`). It's an accessibility requirement for many orgs.

### 2.9 Linked charts / Sheets

* `add_linked_chart(chart, slide, position)` breaks the "slide first" convention every other `add_*()` follows. The README pipeline only works because it returns the slide. Make it `add_linked_chart(slide, chart, position)`, so the README becomes `on_slide_number(4) |> add_linked_chart(chart, in_grid(1, 1)) |> add_text(...)`.
* Missing: **`refresh_linked_charts(presentation | slide | element)`** (`refreshSheetsChart`). That's the whole point of `LINKED` mode.
* `write_gs()` requires a chart that *already exists* on the target sheet (from a template). Either document that loudly or add `add_sheets_chart()` (Sheets `addChart`) for basic chart types. Also, `write_gs()` makes 2 metadata GETs + `sheet_add` + `range_write`. Use `googlesheets4::sheet_properties()` once, or `range_write()` directly (it can create the sheet via `sheet_write()`).
* `sht_id` → `sheet_ref`, `chart_id` → `sheets_chart` (and `get_chart_id()` → `sheets_chart(sheet_ref, which = 1)` or `find_chart()`). Note that `chart_id` is currently both a class name and a property name inside that class.

---

## 3. Public API: keep / rename / remove / add

### 3.1 Export list audit

| Current export | Verdict | Notes |
|---|---|---|
| `new_presentation`, `register_presentation` | **Keep** | Consider adding `from_template(id, title)` (Drive copy, the dominant workflow) and `open_presentation()` as an alias for register. `register_presentation(id = NULL)` docs say name/URL/dribble work, but the param doc says "ID". |
| `presentation` (R6 generator) | Keep exported but document as "for `inherits()` / extension only". Users should call `new_`/`register_` | |
| `get_active_presentation` | **Keep**, add `set_active_presentation(ps)` and `local_presentation(ps)` (withr-style) | |
| `is.presentation`, `is.slide`, `is.slide_position`, `is.spreadsheet` | **Rename** → `is_presentation()`, `is_slide()`, `is_slide_position()` | `is_element` and `is_sht_id` are already snake_case. Pick one style. |
| `slide` (S7 class) | Keep (needed for S7 method registration by others) | Users should go through `on_slide_*()` |
| `on_slide_id`, `on_slide_number`, `on_slide_url`, `on_slide_after`, `on_slide_with_notes` | **Keep** | Make `ps` a normal default (`ps = get_active_presentation()`) instead of `rlang::is_missing()`. Allow vector `n` (return a list) or add `slides(ps)` returning all slides. `on_slide_after()` → also `on_slide_before()` (negative offset is non-obvious). |
| `new_slide` | **Keep, fix** | Return the new `slide`. Add `index =` (insertion point), layouts *by name from the deck's own layouts* (not just `predefinedLayout`), and placeholder filling (`placeholderIdMappings`): `new_slide(layout = "Title and body", title = "Q4", body = "…")`. Drop the `master` arg (it errors unless `NULL`). Drop `verbose` (unused). Put `presentation` last or make it `ps`. |
| `add_text` | **Keep** | Vectorise and drop `add_text_multi` (see below). Accept officer `fpar`/`block_list`. Add `key`, `alt_text`, `autofit`? |
| `add_text_multi` | **Remove/merge** | `add_text()` can recycle `text`/`position`/`text_style`/`...` itself (vctrs-style). `position_base` + function positions are covered by composable locations (§2.5). `pass_strategy` is an implementation detail leaking into the API. |
| `add_image` | **Keep**, change `fit` options (§2.8), generic input | |
| `add_table`, `as_r2slides_table`, `r2slides_table` | **Keep**, add data.frame/gt methods, switch flextable to `information_data_*()` | Maybe keep the `r2slides_table` class internal until it is stable |
| `add_linked_chart` | **Keep**, reorder args | |
| `write_gs` | Keep or rename `write_chart_data()` | Don't call it `write_sheet()`, which collides with googlesheets4 |
| `get_chart_id`, `sht_id`, `chart_id`, `is_sht_id` | **Rename** (§2.9) | |
| `spreadsheet`, `new_spreadsheet`, `register_spreadsheet`, `get_active_spreadsheet`, `is.spreadsheet`, `as_sheets_id.spreadsheet` | **Remove** | Use googlesheets4 directly |
| `slide_position` | **Keep**, reorder to `left, top, width, height`, accept integers, allow negatives | |
| `bounding_box` | Keep | |
| `relative_position`, `define_relative_transformation_function` | **Replace** with `nudge()`/`resize()`/`align_to()` | |
| `in_top_left` … `in_bottom_right` (6) | **Replace** with `in_grid()` (or keep as thin wrappers over `in_grid(…, nrow = 2, ncol = 3)`, computed from page size) | |
| `in_qualtrics_title` | **Remove** (company-specific). `in_placeholder("TITLE")` is the general version | |
| `text_style`, `combine_style`, `style_rule` | **Keep** | See §2.6 |
| `create_styling_request` | **Unexport** | Internal request builder |
| `str_before`, `str_after`, `str_matches` | **Rename** | §2.6 |
| `r2s_color`, `solid_color`, `theme_color`, `visualize_color` | Keep `solid_color`/`theme_color`. Unexport the abstract `r2s_color` (or keep for `S7_inherits` but document it). Rename `visualize_color` → method on `plot()` | Plain strings already work everywhere, which is good |
| `element`, `text_element`, `image_element`, `chart_element`, `table_element`, `shape_element` | Keep the **classes** exported (others need them for S7 methods), but document that users get them from `get_elements()` and don't construct them | |
| `element_type` | Keep | |
| `get_elements` | **Keep** | Add `key =`. Add `get_element()` (singular, errors unless exactly 1) |
| `get_all_elements` | **Remove** | Duplicate of `get_elements(slide)` |
| `get_page_elements` | **Unexport** | Internal tibble used by matching. Or rename `slide_summary()` and make it the officer-like inventory tibble (id, type, key, left, top, width, height, text), which is genuinely useful |
| `get_raw`, `get_position`, `get_text`, `get_text_style`, `get_image`, `get_table`, `get_linked_sheet` | **Keep** | `get_image(download = )`: return a path or magick image. `get_table()` → also `as.data.frame()` wide form |
| `send_to_front`, `send_to_back`, `send_forward`, `send_backward` | **Rename**: `bring_to_front`, `bring_forward`, `send_backward`, `send_to_back` (PowerPoint/Slides UI vocabulary) | |
| `set_replacement_strategy`, `get_replacement_strategy`, `set_match_fn`, `get_match_fn`, `match_by_type_and_position` | Collapse to options + `local_replace_strategy()`. Unexport the matcher internals unless you have a concrete user writing custom matchers | |
| `get_safe_length` | **Unexport** | Internal |
| `peek` | Keep | Add `size = c("small", "medium", "large")` (`thumbnailProperties.thumbnailSize`) and return the PNG path invisibly |
| `query` | Keep **as an advanced escape hatch**, renamed `r2slides_request()` (`query` is very generic and could mask other packages' `query()`). Document it with a full batchUpdate example. Drop `...` "reserved for future expansion" (it silently swallows typos) | |
| `r2slides_auth`, `r2slides_deauth` | **Keep, extend** (§5) | |

### 3.2 Missing verbs (in priority order for 1.0)

1. **Template filling (deck-wide):** `replace_text(ps, pattern, replacement, match_case = TRUE, slides = NULL)` → `replaceAllText`. Also `replace_shapes_with_image(ps, "{{logo}}", image)` and `replace_shapes_with_chart(ps, "{{chart1}}", chart)`. This is how most real Slides automation is done (copy a template, fill tokens), and it needs no coordinates at all.
2. **Slide management:** `delete_slide()`, `duplicate_slide()` (`duplicateObject`; essential for "one slide per segment" reports), `move_slide(slide, to)` (`updateSlidesPosition`), `slides(ps)` (list), `slide_summary(ps)` (tibble: index, id, layout, title text, notes).
3. **Speaker notes write:** `set_notes(slide, text)`. You can already find slides *by* notes but not write them; officer has `set_notes()`.
4. **Element management:** `delete_element()`, `set_position(element, pos)` (`updatePageElementTransform`), `set_text(element, text, style)` (deleteText + insertText; `add_text(element_id =)` covers this today but appends rather than replaces), `set_alt_text()`, `group_elements()`.
5. **Charts:** `refresh_linked_charts()`.
6. **Shapes and lines:** `add_shape(slide, type = "RECTANGLE", position, fill, outline, text)` and `add_line()`. Callout boxes and dividers are common in report decks.
7. **Export/import:** `export_presentation(ps, path, type = c("pdf", "pptx", "png"))` via Drive export; `from_pptx(path)` via `drive_upload(type = "presentation")`. See §4.
8. **Bullets:** `add_text(..., bullets = TRUE)` or accept `officer::unordered_list()`.

### 3.3 Consistency rules worth writing into CONTRIBUTING

* The first argument of every verb is the thing being modified (`slide` for `add_*`/`set_*`, `element` for element verbs, `ps` for deck-wide verbs). Return it invisibly for piping.
* Argument names are consistent: `slide` (not `slide_obj`), `ps` or `presentation` (pick one; today `new_slide` uses `presentation`, the `on_slide_*` helpers use `ps`, and `get_page_elements` uses both), `position`, `text_style`.
* Enumerations are lower-case R-style strings mapped to API enums (`"front"`/`"back"` already does this; `alignment`, `theme` colours and layout names should too, or at least accept both).
* No interactive prompts. Use `rlang::check_installed()` for optional dependencies (already done).

---

## 4. officer interop

The goal is that someone who knows officer can guess r2slides, and code can move between the two.

**Vocabulary mapping (what to mirror):**

| officer | r2slides today | Suggested |
|---|---|---|
| `read_pptx(path)` | `register_presentation(id)` | keep; add `from_pptx(path)` |
| `add_slide(x, layout, master, ..., .dots)` (0.6.8+: fill placeholders with `key = value`; 0.6.9+: `master` optional, `layout_default()`) | `new_slide(presentation, layout)` | `new_slide(ps, layout, ..., index)` with `...` filling placeholders by name |
| `on_slide(x, index)` | `on_slide_number(n, ps)` | keep |
| `move_slide`, `remove_slide` | — | `move_slide`, `delete_slide` |
| `ph_with(x, value, location)` (S3 generic on `value`) | `add_text`/`add_image`/`add_table`/`add_linked_chart` | keep the typed verbs, **and** add a single generic `add_content(slide, value, position, ...)` that dispatches on `value`, so flextable/mschart/gt-style packages can register methods the way they do for `ph_with()` |
| `ph_location(left, top, width, height)` | `slide_position(top, left, width, height)` | reorder args; `as_slide_position()` accepts officer `location_*` objects with explicit coordinates |
| `ph_location_type(type = "title")` | — | `in_placeholder("TITLE")` |
| `ph_location_label(ph_label)` | — | `in_placeholder(label =)` / `in_element()` |
| `ph_location_fullsize()` | — | `in_full_slide()` |
| `ph_location_left/right()` | — | `in_grid(1, 1, ncol = 2)` |
| `slide_summary()`, `layout_summary()`, `layout_properties()` | `get_page_elements()` (internal-ish), `ps$layouts` (raw) | `slide_summary()`, `layout_summary(ps)` tibbles |
| `set_notes()` | — | `set_notes()` |
| `fp_text()` | `text_style()` | `as_text_style(<fp_text>)`; accept `fp_text` anywhere `text_style` is accepted |
| `fpar(ftext(), ftext())`, `block_list()`, `unordered_list()` | `style_rule` partial styling | accept these as `text` in `add_text()` (one paragraph per `fpar`; one run per `ftext`) |
| `external_img(src, width, height)` | `add_image(path)` | method for `external_img` |
| `print(x, target = )` | — | `export_presentation()` |

**Conversion bridges (cheap, high value):**

* `from_pptx(path, title)`: `googledrive::drive_upload(path, type = "presentation")` converts PPTX to native Slides; then `register_presentation()`. Officer users build in officer and push to Slides.
* `export_presentation(ps, "deck.pptx")`: `googledrive::drive_download(type = "pptx")`. Then `officer::read_pptx()` for post-processing or archiving.
* `as_text_style(fp_text)`: maps `font.size`→`font_size`, `bold`, `italic`, `underlined`, `strike`, `color`→`text_color`, `shading.color`→`bg_color`, `font.family`, `vertical.align`. **[verified field names in officer 0.7.9]**
* flextable via `information_data_chunk()` / `_cell()` / `_paragraph()` (§2.7).

Put officer and flextable in Suggests and convert via `rlang::check_installed()`, as you already do.

---

## 5. Google API usage, auth and CRAN

### 5.1 Auth (the CRAN-critical part)

* **Default client.** `inst/client_json.rds` plus `.json_key` in `sysdata.rda` is obfuscation, not secrecy. That's the accepted gargle pattern for installed-app clients (Google considers those secrets non-confidential). The real problem is that the client is in **testing mode with whitelisted users**, so anyone installing from CRAN gets "access blocked". Options:
  1. Verify the app with Google. `presentations` and `spreadsheets` are sensitive scopes, which means an OAuth verification review. Full `drive` is **restricted** and needs an annual third-party security assessment, so drop it.
  2. Ship no usable default and make BYO-client the documented path: `r2slides_auth_configure(client = gargle_oauth_client_from_json(path))`, as googledrive's docs encourage for heavy users.
  3. Do both: verified narrow-scope default plus configure for power users.
* **Scopes:** `presentations` + `drive.file` (files created or opened by the app, non-sensitive), and `spreadsheets` only for the Sheets features. `drive.file` breaks *name* search over the user's whole Drive, so make name lookup opt-in with an explicit message, or ask for `drive.readonly` incrementally.
* **Missing gargle-standard functions:**
  * `r2slides_default_client()` writes the decrypted client JSON to a `tempfile()` and never deletes it. Use `gargle::gargle_oauth_client_from_json()` on a connection or `on.exit(unlink())`.
  * `r2slides_auth(path = )` for service accounts (CI, scheduled reports; very common for report automation).
  * `r2slides_auth(token = )` to share a token from googledrive (`r2slides_auth(token = drive_token())`).
  * `r2slides_auth_configure()`, `r2slides_oauth_client()`, `r2slides_has_token()`, exported `r2slides_token()`, `r2slides_user()`.
* `r2slides_auth()` silently re-auths googledrive and googlesheets4 with the r2slides token. That's convenient, but it overrides whatever the user had configured for those packages. Document it, or do it only when they have no token (`drive_has_token()`).
* Remove the stale developer comments with local Dropbox paths in `R/onload.R`.

### 5.2 HTTP layer

* You depend on gargle (→ httr) **and** import httr2 only for an unused `importFrom(httr2, obfuscated)`. Drop httr2 from Imports.
* Replace `retry_query()` with `gargle::request_retry()`. It handles 429 with `Retry-After` and exponential backoff with jitter, and that's what googledrive and googlesheets4 use. If you keep yours, retry 500/502/504 too, and don't use R's RNG for jitter.
* The discovery-doc machinery (`mthds_slides`, `mthds_sheets`) covers only 5 + 4 endpoints and needs a workaround for gargle#292 on GETs. Fine to keep, but note that it now buys you little over building 9 paths by hand.
* Remove `test_rsp` from `sysdata.rda`: ~1.7 MB in memory, unused.
* Quotas (from the current docs): writes are 60/min **per user** and 600/min per project; reads 600/min/user; `getThumbnail` is an "expensive read" at 60/min/user. There is no documented cap on requests per batch. So one batch per verb isn't only about atomicity: at one write request per element, a 40-slide report hits the per-user write ceiling.
* The Slides API gained comment requests in 2026 (`insertComment`, `addCommentReply`, …). `add_comment(element, text)` is a cheap, unusual feature for review workflows ("flag this number for QA"). It's a post-1.0 idea.

### 5.3 Actual `R CMD check --as-cran` result

Run on R 4.6.2 with all Imports and Suggests installed, `NOT_CRAN=false`, UTF-8 locale: **1 ERROR, 1 WARNING, 1 NOTE.**

* **ERROR (tests).** `[ FAIL 1 | WARN 0 | SKIP 76 | PASS 755 ]`. `test-add_text.R:102` calls `register_presentation(id = TEST_PRESENTATION_ID)` outside any vcr cassette and without a skip, so it makes a live Drive call; here it got a 403. That line isn't needed for the snapshot it guards.
* **WARNING (Rd `\usage`).** Undocumented `...` in `element_type`, `get_image`, `get_linked_sheet`, `get_position`, `get_raw`, `get_table`, `get_text` and `get_text_style`. The S7 generics are declared with only `x`, while methods take more. `get_image` documents `download`, which isn't in `\usage`, and `get_safe_length` has an undocumented `arg_name`. Fix by defining the generics as `function(x, ...)` (this also matters for extensibility: others can't add arguments in their methods otherwise) and documenting `...`.
* **NOTE (incoming).** New submission; the dev-style version 0.0.9076; title not in title case.
* **With `NOT_CRAN=true`:** 42 snapshot failures in color, slide_position, ss_chart_class and style_text. They are stale snapshots: S7 1.0.1 now prints ``Error in `fn()`:`` where they say `Error:`. That will break your CI. Re-accept, or snapshot `conditionMessage()` instead of the printed error.
* **In a C/ASCII locale,** 55 cassette tests fail (`recorded_at must be a date-time`). They pass under UTF-8. CRAN's Debian and Fedora machines run UTF-8, but not all checks do, so investigate. The likely cause is non-ASCII characters in cassettes; this wasn't confirmed.
* `roxygenise()` with roxygen2 8.1.2 regenerates identical NAMESPACE and Rd, so the docs aren't stale.
* The tarball is **2.2 MB**, almost all `tests/fixtures` (53 cassettes, 69 MB uncompressed). Under the 5 MB limit, but trim them (vcr `filter_sensitive_data`, smaller test decks). The cassettes contain the maintainer's email address 24 times; no tokens were found.
* **NEWS.md is stale.** It documents `set_evaluation_strategy()`, `execute_requests()`, `view_request_buffer()`, a `visualize()` generic and `transparent_color()`, none of which exist. Rewrite it for the major release.
* 21 of 85 exports lack `\value`, and ~55 lack `\examples`. The full lists are in `cran_check_report.md`.
* `tests/testthat.R` calls `library()` on vdiffr, googlesheets4 and vcr unconditionally (Suggests must be conditional). Flextable and officer helpers in `setup.R` and `test-tables.R` lack `skip_if_not_installed()`. vcr `record = "once"` means a missing cassette goes live; use `record = "none"` on CRAN.

### 5.4 CRAN checklist (static)

* DESCRIPTION:
  * Title should be title case without "from R" redundancy, e.g. "Create and Edit 'Google Slides' Presentations".
  * Description should quote software names (`'Google Slides'`, `'Google Sheets'`, `'officer'`), avoid "This utilizes", and link the API: `<https://developers.google.com/slides/api>`.
  * Remove `LazyData: true` (there's no `data/` directory; CRAN NOTEs this).
  * `Config/roxygen2/version: 8.0.0` vs `RoxygenNote: 7.3.3`: pick one.
* `glue` is used but not declared (B7).
* `tests/testthat/Rplots.pdf` is committed. Delete it and add it to `.gitignore`.
* All network tests must skip on CRAN. vcr cassettes help, but anything that falls through to a live request (auth in `setup.R`, `download.file` of thumbnails) needs `skip_on_cran()` / `skip_if_offline()`.
* Examples: all wrapped in `if (FALSE)` / `\dontrun{}`. CRAN prefers `@examplesIf r2slides_has_token()` (googledrive's pattern), which lets examples actually run for users with a token. Pure-R helpers (`slide_position()`, `text_style()`, `bounding_box()`, `solid_color()`, `combine_style()`, the selection helpers) should have **runnable** examples.
* `\value` is missing on several exported Rd files (CRAN asks for it on every exported function).
* `utils::assignInMyNamespace(".auth", …)` in `.onLoad` is the standard gargle idiom and is OK.
* The articles are `.Rbuildignore`d, so CRAN gets no vignette. That's fine, but then the README must link the pkgdown site (it does). Also, the README install instructions should become `install.packages("r2slides")`.

---

## 6. Data structures summary

| Structure | Keep? | Change |
|---|---|---|
| `presentation` R6 | yes | read-only active bindings; fields-masked refresh; revision-aware cache; no prompts; drop ledger; quiet option |
| `slide` S7 | yes | no validator network call; no getter network calls; `==` by id |
| `element` S7 family | yes | drop redundant `presentation` prop; classify by capability ("has text") not only shapeType; add `line_element`, `group_element`, `video_element` or fall back to `element` (already) |
| `slide_position` S7 | yes | `left, top, width, height`; numeric (not double-only); negatives allowed; centre rotation fixed; `units`; deferred locations as a sibling class |
| `text_style` S7 | yes | accept lowercase enums; `vertical_align`; numeric-not-double; `as_text_style(fp_text)` |
| `style_rule` S7 | yes | multi-range selectors; UTF-16 indexing; consider unexporting the `+` until semantics are settled |
| `r2s_color` family | yes | fine as is; `col2rgb` silently drops hex alpha (`"#FF000080"`). Map it to `alpha` |
| `r2slides_table`/`table_cell`/`cell_style` | rework | tidy tibbles; built from `information_data_*()` |
| `sht_id`/`chart_id` | rename | `sheet_ref` / `sheets_chart` |
| `spreadsheet` R6 | remove | |
| ledger tibble | remove | replaced by keys |

---

## 7. Prior art

* **rgoogleslides** (request-builder API: `add_create_shape_request()` … `commit_to_slides()`) was **archived from CRAN in June 2025** because reported issues weren't fixed despite reminders. Two lessons: a raw request-builder API is too low-level to attract users, and CRAN will archive a Google-API package whose tests or examples start failing when the API or auth changes. That's another reason to keep every network call out of CRAN-run tests and examples.
* **ladder** handles flextable → native Slides tables only.
* So r2slides would be the only maintained, general-purpose Slides package on CRAN. Worth saying in the README.

## 8. Future-proofing

* **Placeholders and layouts are the future of this package.** Template decks (company masters) are how organisations use Slides. A `layout_summary(ps)` + `in_placeholder()` + `new_slide(layout = "…", title = …, body = …)` trio makes r2slides template-native, and it's exactly where officer users will look.
* **An extension generic** (`add_content()` / `as_image_file()` / `as_r2slides_table()`) means you don't have to support every table or plot package yourself.
* **Keys plus alt-text tags** give you incremental report updates ("re-run the script, update only what changed") with no extra API. Arguably that's the killer feature for recurring reports.
* **Multi-deck work.** The active-presentation global is great interactively. Make sure every function also takes an explicit `ps`/`slide` (most already do) and add `local_presentation()` for scoped scripts and Shiny/plumber use.
* **Google Docs and Sheets siblings.** If you might do `r2docs` later, keep the HTTP/auth layer (`query`, token, retry, batch builder) isolated and free of Slides assumptions now. It already mostly is.
