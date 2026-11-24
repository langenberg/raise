library(RAISE)

# Question cards in the app's Show modals (question sets and exports) ------------

test_that(".build_questions_ui shows meta as a grey line, only where present", {
  qs <- list(
    list(id = 1L, type = "numeric", question = "Q1?", explanation = "E.",
         correct_answer = 1, meta = list(exercise = "6.2")),
    list(id = 2L, type = "numeric", question = "Q2?", explanation = "E.",
         correct_answer = 2)
  )
  html <- as.character(RAISE:::.build_questions_ui(qs))
  expect_equal(lengths(regmatches(html, gregexpr("Meta: ", html, fixed = TRUE))), 1L)
  expect_match(html, "Meta: exercise = 6.2", fixed = TRUE)
  expect_match(html, "never shown to students", fixed = TRUE)
  expect_lt(regexpr("Meta: exercise", html, fixed = TRUE), regexpr("Q1?", html, fixed = TRUE))
})
