#' Get LLM Response from OpenRouter.ai
#'
#' `get_llm_response` sends a prompt to a specified large language model (LLM)
#' through the OpenRouter.ai API and returns the text response. It can also
#' manage conversation history
#'
#' @param user_prompt a string containing the prompt or question for the model
#' @param model_id a string specifying the model to use (e.g., "google/gemini-flash-1.5").
#'        You can find model names on the OpenRouter.ai website
#' @param system_prompt A string defining the role or behavior of the model. This is
#'        only used for the first message in a conversation (when 'context' is NULL)
#' @param context a list representing the conversation history. If provided, the
#'        'system_prompt' is ignored, as the context is assumed to contain the full
#'        history. Defaults to NULL for a new conversation
#' @param temperature an optional numeric value between 0 and 2 that controls the
#'        randomness of the model's output. Higher values mean more "creative"
#'        responses. When `NA` (the default), the parameter is omitted from the
#'        request and the model's own default is used
#' @param reasoning an optional named list controlling extended thinking for models
#'        that support it. Supply exactly one of `effort` or `max_tokens`, and
#'        optionally `exclude`:
#'        \itemize{
#'          \item `effort` — a string level: `"xhigh"`, `"high"`, `"medium"`,
#'            `"low"`, `"minimal"`, or `"none"` (OpenAI-style, e.g. `openai/o4-mini`)
#'          \item `max_tokens` — a positive integer token budget
#'            (Anthropic-style, e.g. `anthropic/claude-opus-4-5`)
#'          \item `exclude` — logical; when `TRUE` the model reasons internally
#'            but reasoning text is not returned in the response (default `FALSE`)
#'        }
#'        When `NULL` (the default), reasoning is disabled and no `reasoning`
#'        parameter is sent to the API
#' @param api_key a string containing your OpenRouter.ai API key. It is strongly
#'        recommended to use the default, which retrieves the key from an
#'        environment variable named `OPENROUTER_API_KEY`
#'
#' @return a list containing four elements: `response`, `context`, `usage`, and
#'         `reasoning`. `usage` is the raw usage object returned by OpenRouter,
#'         including `usage$cost` (total USD charged, accounting for prompt,
#'         completion, reasoning, and cached tokens) and token count fields.
#'         `reasoning` is a character string with the model's reasoning text
#'         when the model returns it (including when reasoning is returned by
#'         default without being requested); `NA_character_` when absent or
#'         when `reasoning$exclude = TRUE`
#'
#' @examples
#' \dontrun{
#' # Make sure to set your API key first
#' # Sys.setenv(OPENROUTER_API_KEY = "your_api_key_here")
#'
#' # First turn of the conversation
#' first_turn <- get_llm_response(
#'   user_prompt = "What are the three main benefits of using R for data analysis?",
#'   model_id = "x-ai/grok-3-mini",
#'   system_prompt = "You are a helpful assistant who provides concise answers."
#' )
#' cat("--- Initial Response ---\n")
#' cat(first_turn$response)
#'
#' # With reasoning enabled using effort level (OpenAI-style)
#' first_turn_reasoning <- get_llm_response(
#'   user_prompt = "What are the three main benefits of using R for data analysis?",
#'   model_id = "openai/o4-mini",
#'   system_prompt = "You are a helpful assistant who provides concise answers.",
#'   reasoning = list(effort = "low")
#' )
#' cat("--- Reasoning Summary ---\n")
#' cat(first_turn_reasoning$reasoning)
#' cat("\n--- Response ---\n")
#' cat(first_turn_reasoning$response)
#'
#' # With reasoning enabled using token budget (Anthropic-style)
#' first_turn_reasoning_tokens <- get_llm_response(
#'   user_prompt = "What are the three main benefits of using R for data analysis?",
#'   model_id = "anthropic/claude-opus-4-5",
#'   system_prompt = "You are a helpful assistant who provides concise answers.",
#'   reasoning = list(max_tokens = 2000)
#' )
#'
#' # Follow-up question using the context from the first turn
#' second_turn <- get_llm_response(
#'   user_prompt = "Can you elaborate on the second benefit you mentioned?",
#'   model_id = "x-ai/grok-3-mini",
#'   context = first_turn$context
#' )
#' cat("\n\n--- Follow-up Response ---\n")
#' cat(second_turn$response)
#' }
get_llm_response <- function(user_prompt,
                             model_id = "x-ai/grok-3-mini",
                             system_prompt = NA_character_,
                             context = NULL,
                             temperature = NA_real_,
                             reasoning = NULL,
                             api_key = Sys.getenv("OPENROUTER_API_KEY")) {

  # Validate API key
  if (api_key == "") {
    stop("API key is not found. Please set the OPENROUTER_API_KEY environment variable or pass it directly to the function.")
  }

  # Validate reasoning parameter if provided
  if (!is.null(reasoning)) {
    if (!is.list(reasoning)) {
      stop("'reasoning' must be a named list, e.g. list(effort = \"low\") or list(max_tokens = 2000).")
    }
    has_effort <- !is.null(reasoning$effort)
    has_tokens <- !is.null(reasoning$max_tokens)
    if (has_effort && has_tokens) {
      stop("'reasoning' must specify only one of 'effort' or 'max_tokens', not both.")
    }
    if (!has_effort && !has_tokens) {
      stop("'reasoning' must contain either 'effort' or 'max_tokens'.")
    }
    if (has_effort) {
      valid_efforts <- c("xhigh", "high", "medium", "low", "minimal", "none")
      if (!reasoning$effort %in% valid_efforts) {
        stop(sprintf(
          "Invalid reasoning$effort: '%s'. Must be one of: %s",
          reasoning$effort, paste(valid_efforts, collapse = ", ")
        ))
      }
    }
    if (has_tokens && (!is.numeric(reasoning$max_tokens) || reasoning$max_tokens < 1)) {
      stop("'reasoning$max_tokens' must be a positive integer.")
    }
    if (!is.null(reasoning$exclude) && !is.logical(reasoning$exclude)) {
      stop("'reasoning$exclude' must be logical (TRUE or FALSE).")
    }
  }

  # API endpoint
  url <- "https://openrouter.ai/api/v1/chat/completions"

  # Headers
  headers <- c(
    "Authorization" = paste("Bearer", api_key),
    "Content-Type" = "application/json"
  )

  # Construct the message list
  messages <- list()

  # Start a new conversation with the system prompt if no context is provided
  if (is.null(context)) {

    # include system prompt if one is provided
    if (is.na(system_prompt)) {
      messages <- list(
        list(role = "user", content = user_prompt)
      )
    } else {
      messages <- list(
        list(role = "system", content = system_prompt),
        list(role = "user", content = user_prompt)
      )
    }

  } else {
    # Continue an existing conversation by appending the new user prompt
    messages <- c(context, list(list(role = "user", content = user_prompt)))
  }

  # Construct the body of the request
  body <- list(
    model = model_id,
    messages = messages
  )

  # Only include temperature if explicitly set
  if (!is.na(temperature)) {
    body$temperature <- temperature
  }

  # Add reasoning parameter if requested
  if (!is.null(reasoning)) {
    body$reasoning <- reasoning
  }

  # Make the POST request
  response <- httr::POST(
    url = url,
    httr::add_headers(.headers = headers),
    body = jsonlite::toJSON(body, auto_unbox = TRUE),
    encode = "json"
  )

  # Check for errors in the response
  if (httr::status_code(response) != 200) {
    error_content <- httr::content(response, "text", encoding = "UTF-8")
    stop(
      sprintf(
        "API request failed with status %d\nError message: %s",
        httr::status_code(response),
        error_content
      )
    )
  }

  # Parse the response content
  parsed_content <- httr::content(response, "parsed")

  # Get usage costs (in tokens)
  usage <- parsed_content$usage

  # Extract the text from the response
  text_response <- parsed_content$choices[[1]]$message$content

  # Extract reasoning content if present.
  # Always attempt extraction — some models return reasoning by default even
  # when not explicitly requested.
  reasoning_content <- parsed_content$choices[[1]]$message$reasoning
  if (is.null(reasoning_content) || !nzchar(reasoning_content)) {
    # Only warn when reasoning was actively requested and exclude is not TRUE,
    # since exclude = TRUE intentionally suppresses reasoning in the response
    exclude_requested <- isTRUE(reasoning$exclude)
    if (!is.null(reasoning) && !exclude_requested) {
      warning(
        sprintf(
          "Reasoning was requested but model '%s' returned no reasoning content. ",
          model_id
        ),
        "The model may not support reasoning. Reasoning will be NA.",
        call. = FALSE
      )
    }
    reasoning_content <- NA_character_
  }

  # Create the assistant's message to be added to the context
  assistant_message <- parsed_content$choices[[1]]$message

  # Update the context for the next turn
  updated_context <- c(messages, list(assistant_message))

  # Return a list containing the response, updated context, usage, and reasoning
  return(list(
    response = text_response,
    context = updated_context,
    usage = usage,
    reasoning = reasoning_content
  ))
}
