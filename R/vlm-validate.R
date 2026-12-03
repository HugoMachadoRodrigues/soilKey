# ================================================================
# Module 2 -- schema-validated extraction loop with retry
#
# Centralises the "call the model -> validate JSON -> on failure,
# show the error and retry" loop used by all extraction functions.
# Returns a parsed R list on success; aborts after `max_retries`
# attempts.
# ================================================================


#' Coerce a chat response to a single character scalar
#'
#' \code{ellmer} chat objects' \code{$chat()} method returns a
#' character vector (possibly with class attributes for ANSI). The
#' \code{MockVLMProvider} returns a plain string. This helper
#' normalises both shapes.
#'
#' @noRd
as_chat_text <- function(x) {
  if (is.character(x)) {
    paste(as.character(x), collapse = "")
  } else if (!is.null(attr(x, "text"))) {
    as.character(attr(x, "text"))
  } else {
    as.character(x)
  }
}


#' Strip a reasoning model's chain-of-thought block
#'
#' Reasoning models (Qwen3, DeepSeek-R1, and the like) emit their thinking
#' inside \code{<think>...</think>} before the answer, which is not valid JSON
#' and would fail the parse even though the JSON that follows is perfect.
#' Removes every such block, including an unterminated one (the model hit the
#' token cap mid-thought), in which case nothing usable remains anyway.
#'
#' @noRd
strip_reasoning_block <- function(text) {
  text <- gsub("(?s)<think>.*?</think>", "", text, perl = TRUE)
  # unterminated <think> (truncated response): drop from the tag onwards
  text <- sub("(?s)<think>.*$", "", text, perl = TRUE)
  trimws(text)
}


#' Extract the outermost JSON object from a noisy response
#'
#' Last-resort rescue for models that wrap the JSON in prose ("Here is the
#' extraction: {...} Let me know if..."). Returns the substring from the first
#' \code{\{} to the last \code{\}} when both are present, else the input
#' unchanged. Deliberately blunt: the result still has to parse and validate,
#' so a wrong guess simply fails the way it would have anyway.
#'
#' @noRd
extract_json_object <- function(text) {
  first <- regexpr("\\{", text, perl = TRUE)
  if (first < 1L) return(text)
  last <- max(gregexpr("\\}", text, perl = TRUE)[[1]])
  if (last < first) return(text)
  substr(text, first, last)
}


#' Strip surrounding code fences from a model response
#'
#' Some models wrap JSON output in \code{```json ... ```} fences
#' despite being told not to. This helper removes a single leading
#' and trailing fence pair if present, leaving the inner content.
#' A reasoning block, when present, is removed first: the fence markers
#' otherwise sit behind the chain-of-thought and never match.
#'
#' @noRd
strip_code_fence <- function(text) {
  text <- strip_reasoning_block(trimws(text))
  text <- sub("^```(?:json)?\\s*\\n?", "", text, perl = TRUE)
  text <- sub("\\n?```\\s*$", "", text, perl = TRUE)
  trimws(text)
}


#' Was a response cut at the provider's output cap?
#'
#' Two signs, either one enough. The provider's own finish reason, when the
#' provider keeps it (an \code{ellmer} chat object reports
#' \code{"max_tokens"} for Anthropic, OpenAI and Gemini alike); and the text
#' itself, for providers that do not (a recorded or mock provider): a
#' reasoning block that never closes, or a JSON object that ends before its
#' last brace (\code{jsonlite} reports "premature EOF").
#'
#' A cut response is not worth a retry. The same prompt under the same cap
#' produces the same cut, so up to v0.9.475 an extraction that outgrew the
#' cap spent all its attempts, and their tokens, before failing
#' (v0.9.476).
#'
#' @noRd
response_truncated <- function(provider, raw) {
  fr <- tryCatch({
    if (is.environment(provider) && is.function(provider$last_turn)) {
      turn <- provider$last_turn()
      if (is.null(turn)) NA_character_ else as.character(turn@finish_reason)
    } else NA_character_
  }, error = function(e) NA_character_)
  if (length(fr) == 1L && identical(fr, "max_tokens")) return(TRUE)

  if (grepl("<think>", raw, fixed = TRUE) &&
      !grepl("</think>", raw, fixed = TRUE)) return(TRUE)
  text <- strip_code_fence(raw)
  first <- regexpr("[{[]", text, perl = TRUE)
  if (first < 1L) return(FALSE)
  msg <- tryCatch({
    jsonlite::fromJSON(substr(text, first, nchar(text)), simplifyVector = FALSE)
    ""
  }, error = function(e) conditionMessage(e))
  grepl("premature EOF", msg, fixed = TRUE)
}


#' Call a provider, validate JSON output, retry on failure
#'
#' Sends \code{prompt} to \code{provider}, parses the response as
#' JSON, and validates it against \code{schema} (a short schema name
#' resolved via \code{load_schema}). If validation fails, the
#' error message is appended to the prompt and the call is retried
#' up to \code{max_retries} times.
#'
#' On success, returns a list with the parsed JSON, the raw text, and
#' the number of attempts taken. On terminal failure, throws.
#' A response cut at the provider's output cap throws at once, with class
#' \code{soilKey_vlm_truncated}, without retrying (see
#' \code{response_truncated}).
#'
#' This is the single place where the VLM-call -> validate -> retry
#' contract is implemented; every user-facing extractor delegates
#' here.
#'
#' @param provider An \code{ellmer} chat object (from
#'        \code{\link{vlm_provider}}) or a \code{MockVLMProvider}
#'        instance. Must expose a \code{$chat(prompt, ...)} method
#'        returning text (or a character vector of length 1).
#' @param prompt Character scalar with the initial prompt.
#' @param schema Short schema name (\code{"horizon"}, \code{"site"}).
#' @param max_retries Integer; total attempts will be at most
#'        \code{1 + max_retries}.
#' @param image Optional \code{ellmer} image content object (e.g.
#'        from \code{ellmer::content_image_file}) to pass alongside
#'        the prompt for multimodal calls.
#' @return A list with elements \code{data} (parsed R object),
#'         \code{raw} (character scalar), \code{attempts} (integer).
#' @noRd
validate_or_retry <- function(provider,
                                prompt,
                                schema,
                                max_retries = 3L,
                                image       = NULL) {

  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    rlang::abort("Package 'jsonlite' is required for VLM extraction.")
  }

  if (is.null(provider) || !is.function(provider$chat)) {
    rlang::abort(paste0(
      "`provider` must expose a `$chat()` method (e.g. an ellmer chat ",
      "object or a MockVLMProvider)."
    ))
  }

  current_prompt <- prompt
  last_error     <- NULL
  attempts       <- 0L
  max_retries    <- as.integer(max_retries)
  total_calls    <- max(1L, 1L + max_retries)

  for (i in seq_len(total_calls)) {
    attempts <- i

    raw_response <- tryCatch(
      if (is.null(image)) provider$chat(current_prompt)
      else                provider$chat(current_prompt, image),
      error = function(e) {
        rlang::abort(sprintf(
          "VLM provider call failed on attempt %d: %s",
          i, conditionMessage(e)
        ))
      }
    )

    raw_full <- as_chat_text(raw_response)
    raw_text <- strip_code_fence(raw_full)

    # 1. Must be parseable JSON. If the model wrapped the object in prose,
    #    retry once on the outermost {...} before spending a whole attempt.
    parsed <- tryCatch(
      jsonlite::fromJSON(raw_text, simplifyVector = FALSE),
      error = function(e) {
        rescued <- extract_json_object(raw_text)
        if (!identical(rescued, raw_text)) {
          alt <- tryCatch(jsonlite::fromJSON(rescued, simplifyVector = FALSE),
                          error = function(e2) NULL)
          if (!is.null(alt)) {
            raw_text <<- rescued   # validate the same text we parsed
            return(alt)
          }
        }
        last_error <<- sprintf("Response is not valid JSON: %s",
                                 conditionMessage(e))
        NULL
      }
    )
    if (is.null(parsed)) {
      if (response_truncated(provider, raw_full)) {
        rlang::abort(c(
          sprintf(paste0(
            "VLM response %d was cut at the provider's output cap, so its ",
            "JSON is incomplete. A retry under the same cap would be cut the ",
            "same way, so none was made."), i),
          i = paste0(
            "Raise the cap: vlm_provider(..., params = ",
            "ellmer::params(max_tokens = 64000)), or split the document.")
        ), class = "soilKey_vlm_truncated")
      }
      current_prompt <- paste0(
        prompt,
        "\n\n---\nYour previous response failed validation:\n",
        last_error,
        "\nPlease return ONLY valid JSON conforming to the schema. ",
        "Do not wrap the JSON in code fences or add any prose."
      )
      next
    }

    # 2. Must conform to the schema.
    val <- validate_against_schema(raw_text, schema)
    if (val$valid) {
      return(list(data = parsed, raw = raw_text, attempts = i))
    }

    last_error <- paste(val$errors, collapse = "; ")
    current_prompt <- paste0(
      prompt,
      "\n\n---\nYour previous response failed schema validation:\n",
      last_error,
      "\nPlease correct the issues and return ONLY valid JSON conforming ",
      "to the schema."
    )
  }

  rlang::abort(sprintf(
    "VLM extraction failed after %d attempt(s). Last validation error: %s",
    attempts, last_error %||% "<unknown>"
  ))
}
