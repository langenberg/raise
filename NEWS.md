# RAISE 0.4.1

### Changes

* Numeric questions: the note under the question now reads "Give your answer with at least N decimal places" instead of "Round your answer to N decimal places". The tolerance (half a unit of the last decimal place, e.g. ±0.005 for 2) already accepted answers with more decimals; the note now says so. Store the unrounded correct answer, so that an answer with more decimals is judged against the exact value.

### Bug fixes

* Exports (TestVision, Canvas, PDF): a line in a code block that starts with `=` (such as the `=====` rulers of a statsmodels or `summary()` output) was read by R/exams as the underline of a section header, so the rest of the question and all its choices were lost (the choices showed as `NA`). In HTML exports `=` inside code blocks is now written as `&#61;` (it still shows as `=`); in PDF exports such a block is indented by one space. Lines starting with `#` were already safe.

# RAISE 0.4.0

Not released yet.

### New features

* **Internal metadata on questions (`meta`).** A question may carry an optional `meta` object of key-value pairs (single strings, numbers or booleans), e.g. `"meta": {"exercise": "6.2"}`, for programs that process the question sets. Students never see it: PDF, Canvas, TestVision and Markdown exports leave it out; `questions_to_json()` passes it on unchanged and `format_questions()` returns it. `load_question_set()` and the app's Show modals display it as a "Meta" line. Validated on every save; empty `meta` is not stored; `update_questions()` keeps the stored `meta` when a replacement leaves it out (or sends `null`), `{}` removes it. The agent's tools and system prompt describe it as optional and to be used only when the user asks. Documented in `?save_question_set` (section "Internal metadata").

# RAISE 0.3.0

Not released yet.

### New features

* **JSON export, one Markdown entry per question.** New `questions_to_json()` and `export_question_sets(destination = "json")` (also in the app's export dialog and the agent's export tool). Each entry has the question's number, set, id and type, the question as Markdown (text, exhibit, choices, rounding note) and, with `answers = TRUE`, the answer part (correct answer, explanation). The Markdown is the same as in `questions_to_markdown()`. For tools that place single questions elsewhere, e.g. each quiz question under its exercise in a notebook. Figures are embedded as data URIs by default.

### Bug fixes

* Exports: two exports with the same label in the same second wrote into the same folder (the second one overwrote `combined.json` and `meta.json` of the first). The second folder now gets a `_2` suffix (`_3`, ...).

# RAISE 0.2.0

Released 2026-11-05.

### New features

* **Any LLM provider.** `run_raise()`, `raise_chat()` and `check_api_key()` take `provider` (an ellmer provider name such as `"openai"`, `"provider/model"`, an ellmer `Chat` object, or a function) and `model`. The default stays Anthropic with `claude-sonnet-4-6`. New `new_llm_chat()`.
* **Any embedding provider for RAG stores.** `run_raise(embed_provider =, embed_model =)` sets the default backend in the "Create RAG store" dialog (`"bm25"` by default); any `ragnar::embed_*()` provider works. New `embed_function()`; `build_rag_store()` has defaults for `provider` and `settings`.
* **Figures in questions.** Session-wide `figures/` folder with content-hash file names; `![alt](figures/<file>)` in any question field; upload in the sidebar (the agent sees uploaded images); agent tools `create_figure` (plots from a study's data), `view_figure`, `list_figures`, `replace_figure`, `delete_figures`; figures in PDF, Canvas, TestVision and Markdown exports. New functions `add_figure()`, `create_figure()`, `list_figures()`, `delete_figures()`, `delete_unused_figures()`, `replace_figure()`.
* **Math** renders in the chat and in all Show modals (LaTeX inside `$...$` is protected from Markdown).
* **Materials:** Show button (PDF page by page at full width with PDF.js; Markdown rendered).
* **Exports:** `answers = FALSE` is ignored with a warning for Canvas/TestVision instead of failing; the app shows a notification, export errors are shown, and the export's Show modal says whether answers are included. Markdown exports with figures download as a ZIP; `questions_to_markdown(figures = "embed")`.
* **Study view:** note explaining correlations of binary/categorical variables (latent score, category order).

### Bug fixes

* Simulation: continuous predictors were stored shifted by their own mean (designed mean 15 became ~30; SD and slopes were right, the intercept of the fitted model was not). Studies simulated before this fix keep the shifted data until re-simulated.
* Question sets: every edit turned `"exhibit": null` into `{}`, after which `load_question_set()` failed. Writes now keep `null`; old files load again.
* RAG stores: with duckdb 2.0, building a store and then searching it in the same R session failed; deleting a store now closes its connection.
* Chat: a figure tool result crashed the stream in shinychat 0.3 ("No method asJSON S3 class: S7_object"); math typesetting no longer stalls after tool calls with images.
* Token/cost display disappeared after the first UI notification (ellmer 0.5 `get_tokens()`).
* Export dialog: checkbox labels use the full width.

### Dependencies

* R 4.6.1; `renv.lock` updated. shinychat pinned to 0.3.0 (0.5.0 evaluated: no math support, see `dev/status.md`). New imports: `DBI`, `base64enc`, `ggplot2`; `magick` suggested (downscales images sent to the model).
