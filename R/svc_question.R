# Stamp sequential integer IDs (1, 2, 3, …) on questions that lack one.
.assign_question_ids <- function(questions) {
  for (i in seq_along(questions)) {
    if (is.null(questions[[i]][["id"]])) questions[[i]][["id"]] <- i
  }
  questions
}

# Return the next unique integer ID for a new question in a set.
# Uses max(existing ids) + 1 so IDs are never reused after deletion.
.next_q_id <- function(existing_questions) {
  if (length(existing_questions) == 0L) return(1L)
  ids <- vapply(existing_questions,
                function(q) as.integer(q[["id"]] %||% 0L), integer(1L))
  max(ids, 0L) + 1L
}

# Return a character vector of validation errors (length 0 = valid).
validate_question <- function(q) {
  c(.validate_question_content(q), .validate_meta(q[["meta"]]))
}

.validate_question_content <- function(q) {
  errors <- character(0)
  for (key in c("type", "question", "explanation")) {
    if (is.null(q[[key]])) errors <- c(errors, paste0("missing required field: '", key, "'"))
  }
  if (length(errors) > 0L) return(errors)

  qtype <- q[["type"]]
  if (!qtype %in% c("multiple_choice", "numeric")) {
    return(c(errors, paste0("unknown question type: '", qtype, "'")))
  }

  if (qtype == "multiple_choice") {
    choices <- q[["choices"]]
    if (!is.list(choices) || length(choices) < 2L) {
      errors <- c(errors, "'choices' must be a list of at least 2 items")
    } else {
      for (i in seq_along(choices)) {
        if (is.null(choices[[i]][["choice"]]))
          errors <- c(errors, paste0("choices[", i, "] missing 'choice'"))
        if (is.null(choices[[i]][["correct"]]))
          errors <- c(errors, paste0("choices[", i, "] missing 'correct'"))
      }
      if (!any(vapply(choices, function(c) isTRUE(c[["correct"]]), logical(1))))
        errors <- c(errors, "at least one choice must have correct: true")
    }
  } else if (qtype == "numeric") {
    if (is.null(q[["correct_answer"]])) {
      errors <- c(errors, "numeric requires 'correct_answer'")
    } else if (!is.numeric(q[["correct_answer"]])) {
      errors <- c(errors, "'correct_answer' must be a number")
    }
  }
  errors
}

# -- Internal metadata (`meta`) --------------------------------------------------
# Documented for users in the "Internal metadata" section of ?save_question_set.

# Validation errors for a question's `meta` (length 0 = valid). NULL and an
# empty object are valid: they mean "no metadata".
.validate_meta <- function(meta) {
  if (is.null(meta) || (is.list(meta) && length(meta) == 0L)) return(character(0))
  keys <- names(meta)
  if (!is.list(meta) || is.null(keys) || !all(nzchar(keys)))
    return("'meta' must be an object of key-value pairs")
  scalar <- function(v) {
    (is.character(v) || is.numeric(v) || is.logical(v)) && length(v) == 1L && !is.na(v)
  }
  errors <- character(0)
  if (anyDuplicated(keys))
    errors <- c(errors, paste0("'meta' has duplicate keys: ",
                               paste(unique(keys[duplicated(keys)]), collapse = ", ")))
  bad <- keys[!vapply(meta, scalar, logical(1L))]
  if (length(bad) > 0L)
    errors <- c(errors, paste0("'meta' values must be single strings, numbers or booleans: ",
                               paste(bad, collapse = ", ")))
  errors
}

# A question is stored without an empty `meta` (null or {}).
.drop_empty_meta <- function(q) {
  if (length(q[["meta"]]) == 0L) q[["meta"]] <- NULL
  q
}

# `meta` of a replacement question: omitted or null keeps the stored value,
# {} removes it, an object replaces it.
.merge_meta <- function(replacement, stored) {
  if (is.null(replacement[["meta"]])) replacement[["meta"]] <- stored[["meta"]]
  .drop_empty_meta(replacement)
}

# One line for people and the agent: "exercise = 6.2; part = b".
format_meta <- function(meta) {
  paste(names(meta), vapply(meta, as.character, ""), sep = " = ", collapse = "; ")
}

#' Validate and write a question set to question_sets/<id>.json.
#'
#' @param question_data Named list matching the question set JSON schema.
#' @param session_path Path to the session folder.
#'
#' @section Internal metadata (`meta`):
#' A question may carry an optional field `meta`: an object of key-value pairs
#' whose values are single strings, numbers or booleans, e.g.
#' `"meta": {"exercise": "6.2"}`. It holds internal information for programs
#' that process the question sets (for example, where a question is placed in
#' course material). Keys and their meaning are up to the user; RAISE checks
#' only the shape. Use it only when such a program needs it.
#'
#' Students never see it: the PDF, Canvas, TestVision and Markdown exports
#' leave it out, and [questions_to_json()] passes it on unchanged.
#' [load_question_set()] and the app show it as a "Meta" line.
#'
#' * `save_question_set()` and [add_questions()]: an empty `meta` (`NULL` or
#'   `{}`) is not stored.
#' * [update_questions()]: a replacement question without `meta` (or with
#'   `NULL`) keeps the stored value; `{}` removes it; an object replaces it.
#'
#' @export
save_question_set <- function(question_data, session_path) {
  if (is.null(question_data[["id"]]))
    stop("save_question_set: 'id' is required")
  if (!is.list(question_data[["questions"]]))
    stop("save_question_set: 'questions' must be a list")

  study_id         <- question_data[["study_id"]]
  source_materials <- question_data[["source_materials"]]
  imported_from    <- question_data[["imported_from"]]
  if ((is.null(study_id) || identical(study_id, "")) &&
      (is.null(source_materials) || length(source_materials) == 0L) &&
      (is.null(imported_from) || identical(imported_from, "")))
    stop("save_question_set: at least one of 'study_id', 'source_materials' or 'imported_from' must be provided")

  all_errors <- character(0)
  for (i in seq_along(question_data[["questions"]])) {
    errs <- validate_question(question_data[["questions"]][[i]])
    if (length(errs) > 0L)
      all_errors <- c(all_errors, paste0("questions[", i, "]: ", errs))
  }
  all_errors <- c(all_errors, check_figure_refs(question_data[["questions"]], session_path))
  if (length(all_errors) > 0L)
    stop(paste0("save_question_set: invalid questions:\n", paste(all_errors, collapse = "\n")))

  question_data$questions <- .assign_question_ids(lapply(question_data$questions, .drop_empty_meta))

  qset_dir <- file.path(session_path, "question_sets")
  dir.create(qset_dir, recursive = TRUE, showWarnings = FALSE)
  dest <- file.path(qset_dir, paste0(question_data[["id"]], ".json"))
  jsonlite::write_json(question_data, dest, pretty = TRUE, auto_unbox = TRUE, digits = NA, null = "null")
  dest
}

#' Delete a question set JSON file from the session folder.
#' @param qset_id Question set identifier (filename without \code{.json}).
#' @param session_path Path to the session folder.
#' @export
delete_question_set <- function(qset_id, session_path) {
  path <- file.path(session_path, "question_sets", paste0(qset_id, ".json"))
  if (file.exists(path)) file.remove(path)
  invisible(NULL)
}

#' Remove specific questions from a question set by their integer IDs.
#' @param qset_id Question set identifier (filename without \code{.json}).
#' @param question_ids Integer vector of question IDs to remove.
#' @param session_path Path to the session folder.
#' @export
remove_questions <- function(qset_id, question_ids, session_path) {
  qset_file <- file.path(session_path, "question_sets", paste0(qset_id, ".json"))
  if (!file.exists(qset_file))
    return(paste0("Error: question set not found: ", qset_id))

  data <- tryCatch(
    jsonlite::read_json(qset_file),
    error = function(e) return(paste0("Error reading question set: ", conditionMessage(e)))
  )
  if (is.character(data)) return(data)

  ids_to_remove <- as.integer(unlist(question_ids))
  before        <- length(data$questions %||% list())
  data$questions <- Filter(
    function(q) !as.integer(q[["id"]] %||% -1L) %in% ids_to_remove,
    data$questions %||% list()
  )
  removed <- before - length(data$questions)

  jsonlite::write_json(data, qset_file, pretty = TRUE, auto_unbox = TRUE, digits = NA, null = "null")
  paste0("Removed ", removed, " question(s) from '", qset_id, "'. ",
         length(data$questions), " question(s) remain.")
}

#' Replace specific questions in a question set (matched by integer id).
#'
#' Each replacement is a full question: fields it leaves out are gone, except
#' `meta`, which is kept unless the replacement sets it (see the section below).
#'
#' @param qset_id Question set identifier (filename without \code{.json}).
#' @param questions List of complete replacement question objects, each with an integer \code{id}.
#' @param session_path Path to the session folder.
#' @inheritSection save_question_set Internal metadata (`meta`)
#' @export
update_questions <- function(qset_id, questions, session_path) {
  qset_file <- file.path(session_path, "question_sets", paste0(qset_id, ".json"))
  if (!file.exists(qset_file))
    return(paste0("Error: question set not found: ", qset_id))

  data <- tryCatch(
    jsonlite::read_json(qset_file),
    error = function(e) return(paste0("Error reading question set: ", conditionMessage(e)))
  )
  if (is.character(data)) return(data)

  for (i in seq_along(questions)) {
    if (is.null(questions[[i]][["id"]]))
      return(paste0("Error: replacement questions[", i, "] is missing 'id'. ",
                    "Call load_question_set first to discover question IDs."))
  }

  all_errors <- character(0)
  for (i in seq_along(questions)) {
    errs <- validate_question(questions[[i]])
    if (length(errs) > 0L)
      all_errors <- c(all_errors, paste0("questions[", i, "]: ", errs))
  }
  all_errors <- c(all_errors, check_figure_refs(questions, session_path))
  if (length(all_errors) > 0L)
    return(paste0("Error: invalid replacement questions:\n", paste(all_errors, collapse = "\n")))

  id_map  <- stats::setNames(questions,
               as.character(vapply(questions, function(q) as.integer(q[["id"]]), integer(1L))))
  updated <- 0L
  data$questions <- lapply(data$questions %||% list(), function(q) {
    key <- as.character(as.integer(q[["id"]] %||% -1L))
    if (is.null(id_map[[key]])) return(q)
    updated <<- updated + 1L
    .merge_meta(id_map[[key]], q)
  })

  supplied_ids <- as.character(vapply(questions, function(q) as.integer(q[["id"]]), integer(1L)))
  found_ids    <- as.character(vapply(data$questions,
                                      function(q) as.integer(q[["id"]] %||% -1L), integer(1L)))
  not_found    <- setdiff(supplied_ids, found_ids)

  jsonlite::write_json(data, qset_file, pretty = TRUE, auto_unbox = TRUE, digits = NA, null = "null")
  msg <- paste0("Updated ", updated, " question(s) in '", qset_id, "'.")
  if (length(not_found) > 0L)
    msg <- paste0(msg, " Warning: IDs not found in set: ", paste(not_found, collapse = ", "), ".")
  msg
}

#' Append new questions to an existing question set.
#' @param qset_id Question set identifier (filename without \code{.json}).
#' @param questions List of new question objects (without \code{id} fields).
#' @param session_path Path to the session folder.
#' @inheritSection save_question_set Internal metadata (`meta`)
#' @export
add_questions <- function(qset_id, questions, session_path) {
  qset_file <- file.path(session_path, "question_sets", paste0(qset_id, ".json"))
  if (!file.exists(qset_file))
    return(paste0("Error: question set not found: ", qset_id))

  data <- tryCatch(
    jsonlite::read_json(qset_file),
    error = function(e) return(paste0("Error reading question set: ", conditionMessage(e)))
  )
  if (is.character(data)) return(data)

  all_errors <- character(0)
  for (i in seq_along(questions)) {
    errs <- validate_question(questions[[i]])
    if (length(errs) > 0L)
      all_errors <- c(all_errors, paste0("questions[", i, "]: ", errs))
  }
  all_errors <- c(all_errors, check_figure_refs(questions, session_path))
  if (length(all_errors) > 0L)
    return(paste0("Error: invalid questions:\n", paste(all_errors, collapse = "\n")))

  questions <- lapply(questions, .drop_empty_meta)
  next_id <- .next_q_id(data$questions %||% list())
  for (i in seq_along(questions)) {
    questions[[i]][["id"]] <- next_id + i - 1L
  }
  data$questions <- c(data$questions %||% list(), questions)

  jsonlite::write_json(data, qset_file, pretty = TRUE, auto_unbox = TRUE, digits = NA, null = "null")
  paste0("Added ", length(questions), " question(s) to '", qset_id, "'. ",
         "Total: ", length(data$questions), " question(s).")
}

# Read every *.json in question_sets/ and return a list of parsed objects.
load_all_question_sets <- function(session_path) {
  qset_dir <- file.path(session_path, "question_sets")
  if (!dir.exists(qset_dir)) return(list())
  files <- sort(list.files(qset_dir, pattern = "\\.json$", full.names = TRUE))
  result <- list()
  for (f in files) {
    tryCatch(
      result <- c(result, list(jsonlite::read_json(f))),
      error = function(e) NULL
    )
  }
  result
}
