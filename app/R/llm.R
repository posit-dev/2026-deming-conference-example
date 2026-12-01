# LLM client for querychat, backed by the Anthropic API.
#
# Configure with environment variables (e.g. in ~/.Renviron, never in git):
#   ANTHROPIC_API_KEY  required
#   RWE_LLM_MODEL      optional Claude model name; defaults to ellmer's default

rwe_chat_client <- function(model = Sys.getenv("RWE_LLM_MODEL", NA)) {
  if (!nzchar(Sys.getenv("ANTHROPIC_API_KEY"))) {
    stop(
      "Set ANTHROPIC_API_KEY (e.g. in ~/.Renviron) to use the chat.",
      call. = FALSE
    )
  }
  ellmer::chat_anthropic(model = if (is.na(model)) NULL else model)
}
