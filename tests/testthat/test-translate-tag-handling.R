testthat::test_that("translate_wh sends tag handling params", {
  captured <- NULL

  result <- testthat::with_mocked_bindings(
    deeplr:::translate_wh(
      text = "Hello",
      target_lang = "EN",
      tag_handling = "html",
      tag_handling_version = "v2",
      auth_key = "k"
    ),
    POST = function(url, body, encode, ...) {
      captured <<- body
      structure(list(), class = "response")
    },
    content = function(response, encoding = "UTF-8") {
      list(translations = list(list(text = "ok", detected_source_language = "EN")))
    },
    status_code = function(response) 200,
    .package = "httr"
  )

  testthat::expect_equal(result, "ok")
  testthat::expect_equal(captured$tag_handling, "html")
  testthat::expect_equal(captured$tag_handling_version, "v2")
})

testthat::test_that("translate2_wh sends tag handling params", {
  captured <- NULL

  result <- testthat::with_mocked_bindings(
    deeplr:::translate2_wh(
      text = "Hello",
      target_lang = "EN",
      tag_handling = "xml",
      tag_handling_version = "v2",
      auth_key = "k"
    ),
    POST = function(url, body, encode, ...) {
      captured <<- body
      structure(list(), class = "response")
    },
    content = function(response, encoding = "UTF-8") {
      list(translations = list(list(text = "ok", detected_source_language = "EN")))
    },
    status_code = function(response) 200,
    .package = "httr"
  )

  testthat::expect_equal(result, "ok")
  testthat::expect_equal(captured$tag_handling, "xml")
  testthat::expect_equal(captured$tag_handling_version, "v2")
})

testthat::test_that("tag_handling_version v2 rejects latency_optimized model", {
  testthat::expect_error(
    deeplr:::translate_wh(
      text = "Hello",
      target_lang = "EN",
      tag_handling_version = "v2",
      model_type = "latency_optimized",
      auth_key = "k"
    ),
    "not compatible"
  )
})
