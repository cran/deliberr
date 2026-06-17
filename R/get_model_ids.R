#' Get Model IDs
#'
#' `get_model_ids` uses OpenRouter to get `provider` and `model` names. The
#' `model_id` can be recreated as `provider/model`. It also returns one binary
#' column for each of the key supported parameters: `temperature`, `reasoning`,
#' `include_reasoning`, `reasoning_effort`, and `max_tokens`
#'
#' @importFrom tidyr separate_wider_delim
#' @importFrom purrr map
#' @importFrom rlang .data
#'
#' @returns a dataframe with columns `provider`, `model`, and one logical column
#' per tracked parameter (`temperature`, `reasoning`, `include_reasoning`,
#' `reasoning_effort`, `max_tokens`), indicating whether the model supports it
#' @export
#'
#' @family LLM methods
#'
#' @examples
#'
#' get_model_ids()
#'
get_model_ids <- function() {
  # Check if model data is already cached (defined in get_dri_llm_data)
  if (is.null(.openrouter_cache$models)) {
    response <- httr::GET("https://openrouter.ai/api/v1/models")
    if (httr::status_code(response) == 200) {
      .openrouter_cache$models <- httr::content(response, "parsed")$data
    } else {
      stop("Failed to fetch model pricing information.")
    }
  }

  # Parameters to expose as binary columns
  tracked_params <- c(
    "temperature",
    "reasoning",
    "include_reasoning",
    "reasoning_effort",
    "max_tokens"
  )

  # Build one row per model with id and supported_parameters
  model_ids <- .openrouter_cache$models %>%
    map(function(m) {
      params <- unlist(m$supported_parameters)
      row <- list(model_id = m$id)
      for (p in tracked_params) {
        row[[p]] <- isTRUE(p %in% params)
      }
      row
    }) %>%
    bind_rows() %>%
    tidyr::separate_wider_delim(
      .data$model_id,
      delim = "/",
      names = c("provider", "model")
    )

  return(model_ids)
}
