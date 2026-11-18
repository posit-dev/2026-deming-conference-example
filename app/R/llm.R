# LLM client for querychat, backed by Azure AI Foundry.
#
# Configure with environment variables (e.g. in ~/.Renviron, never in git):
#   AZURE_AI_API_KEY   required
#   AZURE_AI_ENDPOINT  default below
#   RWE_LLM_MODEL      deployment name, default "grok-4-1-fast-reasoning"
#
# Foundry serves each model family through a different API, so pick by name:
# Claude -> Anthropic Messages API, GPT -> OpenAI Responses API, others (e.g.
# Grok) -> OpenAI-compatible Chat Completions. All four tested deployments
# (gpt-6.1-sol, claude-haiku-5-5, grok-4-1-fast-reasoning, grok-4.7) work.

default_endpoint <- "https://CodeGenModels-EastUS2.services.ai.azure.com"

rwe_chat_client <- function(
  model = Sys.getenv("RWE_LLM_MODEL", "grok-4-1-fast-reasoning")
) {
  endpoint <- sub("/+$", "", Sys.getenv("AZURE_AI_ENDPOINT", default_endpoint))
  key <- Sys.getenv("AZURE_AI_API_KEY")
  if (!nzchar(key)) {
    stop(
      "Set AZURE_AI_API_KEY (e.g. in ~/.Renviron) to use the chat.",
      call. = FALSE
    )
  }

  if (startsWith(model, "claude")) {
    ellmer::chat_anthropic(
      model = model,
      base_url = paste0(endpoint, "/anthropic/v1"),
      credentials = function() key
    )
  } else if (startsWith(model, "gpt")) {
    # Newer GPT models only allow tool calls through the Responses API
    ellmer::chat_openai(
      model = model,
      base_url = paste0(endpoint, "/openai/v1"),
      credentials = function() key,
      api_headers = c(`api-key` = key)
    )
  } else {
    ellmer::chat_openai_compatible(
      base_url = paste0(endpoint, "/openai/v1"),
      name = "Azure AI Foundry",
      model = model,
      credentials = function() key,
      api_headers = c(`api-key` = key)
    )
  }
}
