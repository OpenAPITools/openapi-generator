library(openapi)

# Check the JSON types as well as the R values, including arrays of R6 enums.
for (query in list(Query$new(), DataQuery$new())) {
  stopifnot(identical(query$outcomes, list("SUCCESS", "FAILURE")))
  stopifnot(identical(query$toJSONString(), '{"outcomes":["SUCCESS","FAILURE"]}'))
}

model <- DefaultValue$new()
stopifnot(all(vapply(model$array_string_enum_ref_default, inherits, logical(1), "StringEnumRef")))
values <- jsonlite::fromJSON(model$toJSONString(), simplifyVector = FALSE)
stopifnot(
  identical(values$array_string_enum_ref_default, list("success", "failure")),
  identical(values$array_string_enum_default, list("success", "failure")),
  identical(values$array_string_default, list("failure", "skipped")),
  identical(values$array_integer_default, list(1L, 3L))
)

stopifnot(
  identical(Query$new(outcomes = list())$toJSONString(), '{"outcomes":[]}'),
  is.null(Query$new(outcomes = NULL)$outcomes),
  identical(DefaultValue$new(array_integer_default = c(2L, 4L))$array_integer_default, c(2L, 4L)),
  inherits(try(DefaultValue$new(array_integer_default = "1"), silent = TRUE), "try-error"),
  inherits(try(DefaultValue$new(array_integer_default = 1.5), silent = TRUE), "try-error"),
  inherits(try(Query$new(outcomes = 1), silent = TRUE), "try-error"),
  inherits(try(DefaultValue$new(array_string_enum_ref_default = "success"), silent = TRUE), "try-error")
)
