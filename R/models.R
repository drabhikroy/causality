# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# models.R
# The optional local language model: which models are offered, the settings
# that outlive a session, and the one request the app ever sends a model.
#
# A model in this app has one job. It takes the finished findings of a result
# and puts them into plainer sentences for a general reader. It never sees
# the uploaded data, never produces a number, and its answer appears beneath
# the computed text rather than in place of it, so the two can always be
# compared.

# The models offered in setup, smallest first, each with what it is good at
# and what it costs. These are written for this one job, restating a short
# statistical finding, rather than as general reviews of the models.
model_options <- function() {
  list(
    list(
      id = "llama3.2", min_ram = 8,
      name = "Llama 3.2 (3B)",
      download = "About a 2 GB download",
      memory = "Comfortable on 8 GB of memory",
      speed = "Fast, answers in a few seconds",
      good = "The best first pick. Small, quick, and able to reword a finding without touching its numbers.",
      tradeoff = "Plain wording. On a long set of caveats it can flatten subtle wording rather than clarify it."),
    list(
      id = "gemma3", min_ram = 8,
      name = "Gemma 3 (4B)",
      download = "About a 3 GB download",
      memory = "Comfortable on 8 GB of memory",
      speed = "Fast",
      good = "A newer small model with noticeably natural phrasing for its size.",
      tradeoff = "A slightly larger download than Llama 3.2 for a similar job."),
    list(
      id = "qwen2.5", min_ram = 16,
      name = "Qwen 2.5 (7B)",
      download = "About a 4.5 GB download",
      memory = "Happiest with 16 GB of memory",
      speed = "Moderate",
      good = "Careful with numbers and hedged wording, which suits a finding that must keep its uncertainty intact.",
      tradeoff = "Can read stiff. Slower on machines with 8 GB."),
    list(
      id = "llama3.1", min_ram = 16,
      name = "Llama 3.1 (8B)",
      download = "About a 4.7 GB download",
      memory = "Happiest with 16 GB of memory",
      speed = "Moderate",
      good = "The most natural writing of the four. Findings come back reading as if a person explained them.",
      tradeoff = "The largest download here, and the slowest on modest machines.")
  )
}

# Preferences. Read once when a session starts and written whenever one of
# them changes, so an address or a model is set once rather than every time.
# They belong to the machine rather than to any analysis, so they live in the
# configuration folder R provides for this app.
prefs_path <- function() file.path(causality_dir("config"), "preferences.json")

default_prefs <- function() {
  list(ollama_url = "http://localhost:11434", ollama_model = "llama3.2",
       palette = "standard", theme = "dark", setup_route = "guided")
}

# Each stored value is checked for the shape it must have before it is used,
# because the palette becomes a class name in the page and the address and
# model name are handed to curl and to another program.
pref_value_ok <- function(key, value) {
  switch(key,
    ollama_url = valid_model_address(value),
    ollama_model = valid_model_name(value),
    palette = value %in% PALETTE_NAMES,
    theme = value %in% c("dark", "light"),
    setup_route = value %in% c("guided", "managed"),
    FALSE)
}

# A missing or damaged file gives the defaults, because a preference is never
# important enough to stop the app starting. Unknown keys are dropped, so a
# file from another version cannot add a setting this one does not know.
read_prefs <- function() {
  path <- prefs_path()
  defaults <- default_prefs()
  if (!file.exists(path)) return(defaults)
  parsed <- tryCatch(jsonlite::read_json(path, simplifyVector = TRUE),
                     error = function(e) NULL)
  if (!is.list(parsed)) return(defaults)
  for (key in names(defaults)) {
    value <- parsed[[key]]
    if (!is.null(value) && length(value) == 1 && !is.na(value) &&
        pref_value_ok(key, as.character(value))) {
      defaults[[key]] <- as.character(value)
    }
  }
  defaults
}

write_prefs <- function(values) {
  current <- read_prefs()
  for (key in names(values)) {
    value <- values[[key]]
    if (key %in% names(current) && !is.null(value) && length(value) == 1 &&
        !is.na(value) && pref_value_ok(key, as.character(value))) {
      current[[key]] <- as.character(value)
    }
  }
  tryCatch({
    jsonlite::write_json(current, prefs_path(), auto_unbox = TRUE, pretty = TRUE)
    invisible(TRUE)
  }, error = function(e) invisible(FALSE))
}

# Sends the finished findings to the model and returns its rewording, or a
# sentence saying why there is none. Every failure is an answer rather than
# an error, because a missing model is an ordinary state for this app.
restate_with_model <- function(prompt, base_url, model) {
  if (!valid_model_address(base_url)) {
    return(list(ok = FALSE, message = "The model address in Settings is not a web address, so nothing was sent. It should look like http://localhost:11434."))
  }
  if (!valid_model_name(model)) {
    return(list(ok = FALSE, message = "The model name in Settings is not one a model server would recognize."))
  }
  if (!requireNamespace("curl", quietly = TRUE)) {
    return(list(ok = FALSE, message = "The curl package is not installed, so the app cannot reach a local model. Run install.packages(\"curl\") in R."))
  }
  body <- jsonlite::toJSON(list(model = model, prompt = prompt, stream = FALSE),
                           auto_unbox = TRUE)
  h <- curl::new_handle()
  curl::handle_setopt(h, post = TRUE, postfields = body, timeout = 90,
                      connecttimeout = 5)
  curl::handle_setheaders(h, "Content-Type" = "application/json")
  out <- tryCatch(curl::curl_fetch_memory(paste0(sub("/+$", "", base_url), "/api/generate"), h),
                  error = function(e) NULL)
  if (is.null(out) || out$status_code != 200) {
    return(list(ok = FALSE, message = "No local model answered. Open Local models in the header to check that one is installed and running."))
  }
  parsed <- tryCatch(jsonlite::fromJSON(rawToChar(out$content)), error = function(e) NULL)
  if (is.null(parsed) || !is.character(parsed$response) || !nzchar(parsed$response)) {
    return(list(ok = FALSE, message = "The local model answered in a form this app could not read."))
  }
  list(ok = TRUE, text = strip_preamble(trimws(parsed$response)))
}

# Models often open by announcing what they are about to do, despite being
# told not to. A first paragraph that is one short sentence ending in a colon
# is that announcement, a narrow enough shape to remove without touching a
# real finding.
strip_preamble <- function(text) {
  parts <- strsplit(text, "\n[[:space:]]*\n")[[1]]
  if (length(parts) > 1 && nchar(parts[1]) < 160 && grepl(":\\s*$", parts[1])) {
    parts <- parts[-1]
  }
  paste(parts, collapse = "\n\n")
}
