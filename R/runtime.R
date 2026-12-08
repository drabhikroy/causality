# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# runtime.R
# The local model runtime. Everything here is about getting a language
# model onto the reader's own machine and keeping it there between
# sessions. None of it is required to use the app.
#
# Two routes are offered, and the choice is the reader's rather than
# ours. Guided setup detects what is present, says what is missing, and
# gives the exact command to fix it, executing nothing. Managed setup
# downloads the Ollama release into a directory belonging to this app
# and runs it from there, which installs nothing into the system and can
# be removed by deleting one folder.
#
# The managed route asks before it downloads and says how large the
# download is. The hardware report asks before it reads anything and
# says exactly what it will read. Neither runs on its own.

suppressPackageStartupMessages({
  library(jsonlite)
})

# Where this app keeps things between sessions. R gives every package a
# place for each of these, so nothing is written beside the source or
# into a home directory at random.
causality_dir <- function(which = c("data", "config")) {
  which <- match.arg(which)
  path <- tools::R_user_dir("causality", which)
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
  path
}

# The platform, named the way the Ollama release assets are named. An
# unknown platform is not a failure: it means the managed route is not
# offered and the guided route is.
host_platform <- function() {
  info <- Sys.info()
  arch <- R.version$arch
  if (identical(as.character(info["sysname"]), "Darwin")) {
    return(list(id = "darwin", label = "macOS",
                asset = "ollama-darwin.tgz", packing = "gzip"))
  }
  if (identical(as.character(info["sysname"]), "Linux")) {
    asset <- if (grepl("aarch64|arm", arch)) {
      "ollama-linux-arm64.tar.zst"
    } else {
      "ollama-linux-amd64.tar.zst"
    }
    return(list(id = "linux", label = "Linux", asset = asset,
                packing = "zstd"))
  }
  if (identical(as.character(info["sysname"]), "Windows")) {
    # The vendor does publish a Windows archive, but the managed route
    # starts and stops a server process in ways that have only been
    # exercised on macOS and Linux, so Windows gets the guided route.
    return(list(id = "windows", label = "Windows", asset = NA_character_,
                packing = NA_character_))
  }
  list(id = "unknown", label = "this system", asset = NA_character_,
       packing = NA_character_)
}

# The one command a reader needs for the guided route, per platform.
install_command <- function(platform = host_platform()) {
  switch(platform$id,
    darwin = "brew install ollama",
    linux  = "curl -fsSL https://ollama.com/install.sh | sh",
    windows = "winget install Ollama.Ollama",
    "See https://ollama.com/download")
}

# The hardware report. This function reads nothing until it is called,
# and it is only called from a control the reader presses after being
# told what it reads. It reports four things: the operating system, the
# amount of memory, the number of cores, and whether a discrete graphics
# processor is present. Nothing is sent anywhere; the values are used to
# say which models will fit.
machine_report <- function() {
  info <- Sys.info()
  platform <- host_platform()
  cores <- tryCatch(parallel::detectCores(logical = TRUE),
                    error = function(e) NA_integer_)

  bytes <- tryCatch({
    if (platform$id == "darwin") {
      as.numeric(system2("sysctl", c("-n", "hw.memsize"), stdout = TRUE))
    } else if (platform$id == "linux") {
      line <- grep("^MemTotal", readLines("/proc/meminfo", warn = FALSE),
                   value = TRUE)[1]
      as.numeric(gsub("[^0-9]", "", line)) * 1024
    } else if (platform$id == "windows") {
      out <- system2("wmic",
                     c("computersystem", "get", "TotalPhysicalMemory"),
                     stdout = TRUE)
      as.numeric(gsub("[^0-9]", "", paste(out, collapse = " ")))
    } else {
      NA_real_
    }
  }, error = function(e) NA_real_, warning = function(e) NA_real_)

  gpu <- tryCatch({
    if (platform$id == "darwin") {
      # Apple silicon shares memory between the processor and the
      # graphics unit, which is why it runs models well at modest
      # memory sizes, so it is worth naming.
      grepl("Apple", paste(system2("sysctl", c("-n", "machdep.cpu.brand_string"),
                                   stdout = TRUE), collapse = " "))
    } else if (platform$id == "linux") {
      nzchar(Sys.which("nvidia-smi"))
    } else {
      FALSE
    }
  }, error = function(e) FALSE, warning = function(e) FALSE)

  list(
    os = platform$label,
    ram_gb = if (is.finite(bytes)) round(bytes / 1024^3, 1) else NA_real_,
    cores = cores,
    accelerated = isTRUE(gpu)
  )
}

# Whether a server address points at this machine. The app promises
# that nothing leaves the computer, and the only way anything could is a
# model address that names another one. That can be deliberate, such as
# a model server elsewhere on a home network, so it is allowed, but it is
# said out loud rather than happening quietly.
is_local_address <- function(url) {
  if (!is.character(url) || length(url) != 1 || !nzchar(url)) return(TRUE)
  host <- sub("^[A-Za-z][A-Za-z0-9+.-]*://", "", url)
  host <- sub("[/?#].*$", "", host)
  host <- sub("^.*@", "", host)
  host <- if (startsWith(host, "[")) sub("^\\[([^]]*)\\].*$", "\\1", host) else sub(":[0-9]*$", "", host)
  host <- tolower(host)
  host %in% c("localhost", "::1", "0:0:0:0:0:0:0:1") ||
    grepl("^127(\\.[0-9]{1,3}){3}$", host) || grepl("\\.localhost$", host)
}

# Whether a model address is one this app will send a request to. Only
# plain web addresses qualify. curl would also follow file and other
# schemes, and an address read from a preferences file or typed into a
# box should never be able to turn a status check into a read of a local
# file.
valid_model_address <- function(url) {
  is.character(url) && length(url) == 1 && !is.na(url) &&
    nchar(url) <= 2048 && !grepl("[[:space:][:cntrl:]]", url) &&
    grepl("^https?://[^/?#@]+", url, ignore.case = TRUE)
}

# Whether the person using this session is sitting at this machine.
# Causality is a local app, but nothing stops someone from serving it to
# others, and in that case the controls that download a runtime, start
# a process, or read the hardware would act on the server for whoever
# opened the page. The address comes from the socket itself, not from
# anything the page sends, and a forwarding header means a proxy stands
# in front, so the real visitor is somewhere else. A session with no
# request at all is a test harness, which is local by construction.
client_is_local <- function(request) {
  addr <- tryCatch(suppressWarnings(request$REMOTE_ADDR),
                   error = function(e) NULL)
  if (is.null(addr) || length(addr) != 1 || !nzchar(addr)) return(TRUE)
  forwarded <- tryCatch(suppressWarnings(request$HTTP_X_FORWARDED_FOR),
                        error = function(e) NULL)
  if (!is.null(forwarded) && nzchar(forwarded)) return(FALSE)
  addr <- sub("^::ffff:", "", tolower(addr))
  addr %in% c("::1", "localhost") ||
    grepl("^127(\\.[0-9]{1,3}){3}$", addr)
}

# Is a server answering at this address, and what does it hold. The
# check is a plain request for the model list, which is the cheapest
# thing an Ollama server will answer.
ollama_status <- function(base_url = "http://localhost:11434") {
  if (!valid_model_address(base_url)) {
    return(list(running = FALSE, models = character(0),
                message = paste("That address is not a web address, so",
                                "nothing was sent to it. It should look",
                                "like http://localhost:11434.")))
  }
  if (!requireNamespace("curl", quietly = TRUE)) {
    return(list(running = FALSE, models = character(0),
                message = paste("The curl package is not installed, so the",
                                "app cannot reach a local server.")))
  }
  out <- tryCatch({
    handle <- curl::new_handle(timeout = 3L)
    resp <- curl::curl_fetch_memory(paste0(sub("/$", "", base_url),
                                           "/api/tags"), handle)
    if (resp$status_code != 200) stop("status ", resp$status_code)
    parsed <- jsonlite::fromJSON(rawToChar(resp$content))
    names <- if (is.null(parsed$models)) character(0) else parsed$models$name
    list(running = TRUE, models = as.character(names),
         message = "A local server is answering.")
  }, error = function(e) {
    list(running = FALSE, models = character(0),
         message = "No local server is answering at this address.")
  })
  out
}

# Where the managed copy lives, and whether it is there. A binary the
# app downloaded is preferred over one on the path only when the reader
# chose the managed route, so both are reported and the caller decides.
managed_root <- function() file.path(causality_dir("data"), "ollama")

managed_binary <- function() {
  # The vendor archive has unpacked into both of these shapes across its
  # releases, so both are looked for.
  candidates <- c(
    file.path(managed_root(), "runtime", "bin", "ollama"),
    file.path(managed_root(), "runtime", "ollama")
  )
  found <- candidates[file.exists(candidates)]
  if (length(found) > 0) found[1] else NA_character_
}

system_binary <- function() {
  path <- Sys.which("ollama")
  if (nzchar(path)) unname(path) else NA_character_
}

# Everything the setup screen needs in one call, so the screen never has
# to work out what is true from three separate places.
runtime_state <- function(base_url = "http://localhost:11434") {
  platform <- host_platform()
  managed <- managed_binary()
  system <- system_binary()
  status <- ollama_status(base_url)
  list(
    platform = platform,
    managed_available = !is.na(platform$asset),
    managed_path = managed,
    system_path = system,
    installed = !is.na(managed) || !is.na(system),
    running = status$running,
    models = status$models,
    message = status$message,
    command = install_command(platform)
  )
}

# Where the vendor publishes each release. The checksum list sits beside
# the archives in the same release, so both always describe the same
# version.
RELEASE_BASE <- "https://github.com/ollama/ollama/releases/latest/download/"

# The SHA-256 of a file on disk, or NA when nothing here can compute
# one. R gained a built-in for this in 4.5. Before that, macOS ships
# shasum and Linux ships sha256sum, and one of the two is nearly always
# present.
file_sha256 <- function(path) {
  tools_ns <- asNamespace("tools")
  if (exists("sha256sum", envir = tools_ns, inherits = FALSE)) {
    return(unname(tolower(get("sha256sum", envir = tools_ns)(path))))
  }
  quoted <- shQuote(path)
  out <- if (nzchar(Sys.which("shasum"))) {
    tryCatch(system2("shasum", c("-a", "256", quoted), stdout = TRUE,
                     stderr = FALSE), error = function(e) character(0))
  } else if (nzchar(Sys.which("sha256sum"))) {
    tryCatch(system2("sha256sum", quoted, stdout = TRUE, stderr = FALSE),
             error = function(e) character(0))
  } else {
    character(0)
  }
  first <- if (length(out) > 0 && !is.na(out[1])) out[1] else ""
  hash <- tolower(sub("\\s.*$", "", first))
  if (grepl("^[0-9a-f]{64}$", hash)) hash else NA_character_
}

# Whether this machine can verify and unpack the archive at all. Both
# are checked before anything is fetched, so a reader is never sent
# through a long download only to learn at the end that it cannot be
# opened.
can_verify <- function() {
  exists("sha256sum", envir = asNamespace("tools"), inherits = FALSE) ||
    nzchar(Sys.which("shasum")) || nzchar(Sys.which("sha256sum"))
}

can_unpack <- function(packing) {
  if (!nzchar(Sys.which("tar"))) return(FALSE)
  if (identical(packing, "zstd")) return(nzchar(Sys.which("zstd")))
  TRUE
}

# Reads the checksum the vendor publishes for one asset. The list is a
# plain sha256sum file, one "hash  ./name" line per asset.
published_checksum <- function(asset) {
  text <- tryCatch({
    resp <- curl::curl_fetch_memory(paste0(RELEASE_BASE, "sha256sum.txt"),
                                    curl::new_handle(timeout = 30L))
    if (resp$status_code != 200) stop("status ", resp$status_code)
    rawToChar(resp$content)
  }, error = function(e) "")
  checksum_for(text, asset)
}

checksum_for <- function(text, asset) {
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  for (line in lines) {
    parts <- strsplit(trimws(line), "[[:space:]]+")[[1]]
    if (length(parts) == 2 && sub("^\\./", "", parts[2]) == asset &&
        grepl("^[0-9a-fA-F]{64}$", parts[1])) {
      return(tolower(parts[1]))
    }
  }
  NA_character_
}

# The archive size, asked for before the download starts so progress
# can be reported as a share of the whole. Unknown is an answer too.
remote_size <- function(url) {
  size <- tryCatch({
    resp <- curl::curl_fetch_memory(url, curl::new_handle(
      nobody = TRUE, followlocation = TRUE, timeout = 30L))
    headers <- curl::parse_headers_list(resp$headers)
    length_field <- headers[["content-length"]]
    if (is.null(length_field)) NA_real_ else as.numeric(length_field[1])
  }, error = function(e) NA_real_)
  if (length(size) == 1 && is.finite(size) && size > 0) size else NA_real_
}

tar_flags <- function(packing) if (identical(packing, "zstd")) "--zstd" else "-z"

# The names inside an archive, read without extracting anything.
archive_members <- function(archive, packing) {
  out <- system2("tar", c(tar_flags(packing), "-tf", shQuote(archive)),
                 stdout = TRUE, stderr = FALSE)
  status <- attr(out, "status")
  if (!is.null(status) && status != 0) stop("the archive could not be read")
  out
}

# A member name that could land outside the folder it is unpacked into.
# Absolute paths, parent steps, drive letters, and backslashes are all
# refused. The vendor archive never contains any of them, so a name of
# this shape means the file is not the vendor archive.
unsafe_members <- function(names) {
  bad <- grepl("^/", names) | grepl("(^|/)\\.\\.(/|$)", names) |
    grepl("^[A-Za-z]:", names) | grepl("\\\\", names)
  names[bad]
}

# After unpacking, every link has to resolve to somewhere inside the
# folder. The vendor archive carries library links such as
# libggml.dylib pointing at libggml.1.dylib, which pass; a link that
# reaches anywhere else does not.
links_escape <- function(folder) {
  home <- normalizePath(folder, mustWork = TRUE)
  # The walk is written out rather than left to list.files, because
  # list.files descends through a link to a directory, which here would
  # mean walking whatever the link points at.
  found <- character(0)
  pending <- folder
  while (length(pending) > 0) {
    here <- pending[1]
    pending <- pending[-1]
    entries <- list.files(here, all.files = TRUE, full.names = TRUE,
                          no.. = TRUE)
    for (entry in entries) {
      if (nzchar(Sys.readlink(entry))) {
        target <- normalizePath(entry, mustWork = FALSE)
        if (!startsWith(target, paste0(home, .Platform$file.sep))) {
          found <- c(found, entry)
        }
      } else if (dir.exists(entry)) {
        pending <- c(pending, entry)
      }
    }
  }
  found
}

# The managed download. The archive goes into this app's own data
# directory and is unpacked there. Nothing is written outside it, and
# removing that one directory removes everything this function did.
#
# The order of the steps is the point. The published checksum is read
# first, the archive is checked against it before it is opened, the
# names inside are checked before anything is unpacked, and the links
# are checked after. A failure at any step deletes what was written and
# installs nothing.
#
# The caller supplies a reporter so progress can be shown on screen.
# Returns a list with ok and message, never a condition, because the
# calling screen has to say something either way.
managed_install <- function(report = function(text) invisible(NULL)) {
  platform <- host_platform()
  if (is.na(platform$asset)) {
    return(list(ok = FALSE, message = paste(
      "A managed runtime is not offered on", platform$label,
      "yet. Use the guided route instead.")))
  }
  if (!requireNamespace("curl", quietly = TRUE)) {
    return(list(ok = FALSE, message = paste(
      "The managed route needs the curl package, which is not installed.",
      "Run install.packages(\"curl\") in R, or use the guided route.")))
  }
  if (!can_verify()) {
    return(list(ok = FALSE, message = paste(
      "This machine has no way to compute a SHA-256 checksum, so the",
      "download could not be verified and was not started. Use the",
      "guided route instead.")))
  }
  if (!can_unpack(platform$packing)) {
    return(list(ok = FALSE, message = paste(
      "The runtime for this system is packed with zstd, and the zstd",
      "program was not found, so the download was not started. Install",
      "zstd with your package manager, or use the guided route.")))
  }

  url <- paste0(RELEASE_BASE, platform$asset)
  root <- managed_root()
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  archive <- file.path(root, paste0(platform$asset, ".part"))
  target <- file.path(root, "runtime")

  result <- tryCatch({
    report("Reading the published checksum.")
    expected <- published_checksum(platform$asset)
    if (is.na(expected)) {
      stop("the published checksum for this download could not be read")
    }
    total <- remote_size(url)

    # The download is streamed in chunks rather than fetched in one
    # blocking call, so the reader is told how far along it is. Minutes of
    # silence would read as a failure rather than as work.
    connection <- file(archive, open = "wb")
    on.exit(try(close(connection), silent = TRUE), add = TRUE)
    seen <- 0
    last_said <- 0
    curl::curl_fetch_stream(url, function(chunk) {
      writeBin(chunk, connection)
      seen <<- seen + length(chunk)
      megabytes <- seen / 1024^2
      # Reporting every chunk would spend more time on messages than
      # on the download, so it speaks every five megabytes.
      if (megabytes - last_said >= 5) {
        last_said <<- megabytes
        report(if (is.finite(total)) {
          sprintf("Downloaded %.0f of %.0f MB.", megabytes, total / 1024^2)
        } else {
          sprintf("Downloaded %.0f MB.", megabytes)
        })
      }
    }, handle = curl::new_handle(failonerror = TRUE))
    close(connection)

    report("Checking the download against the published checksum.")
    actual <- file_sha256(archive)
    if (!identical(actual, expected)) {
      stop("the download does not match the published checksum, so it ",
           "was deleted unopened")
    }

    bad <- unsafe_members(archive_members(archive, platform$packing))
    if (length(bad) > 0) {
      stop("the archive holds paths that point outside its own folder")
    }

    report("Unpacking the download.")
    unlink(target, recursive = TRUE, force = TRUE)
    dir.create(target, recursive = TRUE, showWarnings = FALSE)
    out <- system2("tar", c(tar_flags(platform$packing), "-xf",
                            shQuote(archive), "-C", shQuote(target)),
                   stdout = FALSE, stderr = FALSE)
    if (!identical(as.integer(out), 0L)) stop("the archive did not unpack")
    unlink(archive)
    if (length(links_escape(target)) > 0) {
      unlink(target, recursive = TRUE, force = TRUE)
      stop("the archive holds links that point outside its own folder")
    }

    binary <- managed_binary()
    if (is.na(binary)) stop("the archive held no ollama program")
    Sys.chmod(binary, "0755")
    list(ok = TRUE, message = paste(
      "The runtime is installed at", target, "and matched the checksum",
      "the vendor publishes."))
  }, error = function(e) {
    # Whatever was written stays useless without the rest, and a
    # download that failed its checksum should not sit on disk at all.
    unlink(archive)
    if (!dir.exists(file.path(target, "bin")) &&
        !file.exists(file.path(target, "ollama"))) {
      unlink(target, recursive = TRUE, force = TRUE)
    }
    list(ok = FALSE, message = paste0(
      "Nothing was installed: ", conditionMessage(e), ". The guided ",
      "route is always available as a fallback."))
  })
  result
}

# Starts a server from whichever binary is present, in the background,
# so the app stays responsive. A server that is already answering is
# left alone rather than started twice.
managed_start <- function(base_url = "http://localhost:11434",
                          report = function(text) invisible(NULL)) {
  if (ollama_status(base_url)$running) {
    return(list(ok = TRUE, message = "A server was already running."))
  }
  managed <- managed_binary()
  binary <- if (is.na(managed)) system_binary() else managed
  if (is.na(binary)) {
    return(list(ok = FALSE, message = paste(
      "No runtime is installed yet, so there is nothing to start.")))
  }
  # A managed server keeps its models inside this app's folder rather
  # than in the home directory, so removing the runtime from the setup
  # screen really does remove everything it downloaded. A system install
  # keeps its own store and is left to it.
  env <- if (is.na(managed)) {
    character(0)
  } else {
    paste0("OLLAMA_MODELS=", shQuote(file.path(managed_root(), "models")))
  }
  tryCatch({
    report("Starting the server.")
    system2(binary, "serve", wait = FALSE, env = env,
            stdout = file.path(causality_dir("data"), "ollama-serve.log"),
            stderr = file.path(causality_dir("data"), "ollama-serve.log"))
    # A first start takes longer than a later one, because the runtime
    # sets up its own store before it binds a port. A short wait would
    # report failure on a server that is simply still getting ready, so
    # the wait runs to thirty seconds and says what it is doing rather
    # than going quiet.
    for (i in 1:30) {
      Sys.sleep(1)
      if (ollama_status(base_url)$running) {
        return(list(ok = TRUE, message = "The server is answering."))
      }
      report(sprintf("Waiting for the server to answer (%d seconds).", i))
    }
    list(ok = FALSE, message = paste(
      "The server was started but has not answered in thirty seconds.",
      "It may still be setting itself up. Press Check again in a",
      "moment, and see the log at",
      file.path(causality_dir("data"), "ollama-serve.log"), "if it does",
      "not appear."))
  }, error = function(e) {
    list(ok = FALSE, message = paste("The server did not start:",
                                     conditionMessage(e)))
  })
}

# Downloads one model through whichever binary is present. This is a
# fetch into the runtime's own store rather than a system install, which
# is why it can be offered on both routes.
# A model name is handed to another program as an argument. On macOS
# and Linux system2() joins its arguments into one line and gives it to
# the shell unquoted, so a name holding a semicolon would run as a
# second command. Two defenses stand here, and either alone would be
# enough. The shape a model name may have is narrow and well known, so
# it is checked rather than trusted, which also stops a name beginning
# with a dash from arriving as an option. And the name is quoted for the
# shell where it is used, so loosening this pattern later cannot quietly
# open a way in.
valid_model_name <- function(name) {
  is.character(name) && length(name) == 1 && nzchar(name) &&
    nchar(name) <= 128 &&
    grepl("^[A-Za-z0-9][A-Za-z0-9._/:-]*$", name)
}

pull_model <- function(name, report = function(text) invisible(NULL)) {
  if (!valid_model_name(name)) {
    return(list(ok = FALSE, message = paste(
      "That is not a model name. Names are letters, numbers, and the",
      "punctuation a registry uses, such as llama3.2 or qwen2.5:7b.")))
  }
  binary <- managed_binary()
  if (is.na(binary)) binary <- system_binary()
  if (is.na(binary)) {
    return(list(ok = FALSE, message = paste(
      "No runtime is installed, so there is nothing to download a model",
      "with. Set one up first.")))
  }
  tryCatch({
    report(paste("Downloading", name, "through the runtime."))
    code <- system2(binary, c("pull", shQuote(name)), stdout = TRUE,
                    stderr = TRUE)
    status <- attr(code, "status")
    if (!is.null(status) && status != 0) {
      stop(paste(utils::tail(code, 3), collapse = " "))
    }
    list(ok = TRUE, message = paste(name, "is ready."))
  }, error = function(e) {
    list(ok = FALSE, message = paste("That model did not download:",
                                     conditionMessage(e)))
  })
}

# Removes one model from the runtime's store. This is the counterpart to
# a download and belongs beside it: an app that can fill a disk should
# be able to empty it again without sending the reader to a terminal.
remove_model <- function(name) {
  if (!valid_model_name(name)) {
    return(list(ok = FALSE, message = "That is not a model name."))
  }
  binary <- managed_binary()
  if (is.na(binary)) binary <- system_binary()
  if (is.na(binary)) {
    return(list(ok = FALSE, message = "No runtime is installed."))
  }
  tryCatch({
    out <- system2(binary, c("rm", shQuote(name)), stdout = TRUE,
                    stderr = TRUE)
    status <- attr(out, "status")
    if (!is.null(status) && status != 0) {
      stop(paste(utils::tail(out, 2), collapse = " "))
    }
    list(ok = TRUE, message = paste(name, "has been removed."))
  }, error = function(e) {
    list(ok = FALSE, message = paste("That model was not removed:",
                                     conditionMessage(e)))
  })
}

# Removes the managed runtime and everything it downloaded. Only the
# managed copy can be removed this way, and that is the honest limit:
# the app put that folder there and can take it away, while a runtime
# installed through a package manager belongs to the system and should
# be removed the same way it arrived.
remove_runtime <- function() {
  if (is.na(managed_binary())) {
    return(list(ok = FALSE, message = paste(
      "There is no managed runtime to remove. A runtime installed",
      "another way should be removed the way it was installed, which",
      "for Homebrew is brew uninstall ollama.")))
  }
  root <- managed_root()
  tryCatch({
    unlink(root, recursive = TRUE, force = TRUE)
    if (dir.exists(root)) stop("the folder could not be deleted")
    list(ok = TRUE, message = paste(
      "The managed runtime and every model it held have been removed",
      "from", root))
  }, error = function(e) {
    list(ok = FALSE, message = paste("The runtime was not removed:",
                                     conditionMessage(e),
                                     "The folder is at", root))
  })
}

# Which of the catalog models fit the machine that was reported. The
# memory figures are the working set each model needs with room for the
# rest of the machine, which is why they sit above the download size.
model_fit <- function(report) {
  ram <- report$ram_gb
  vapply(model_options(), function(m) {
    needs <- m$min_ram
    if (!is.finite(ram)) return("unknown")
    if (ram >= needs + 4) "comfortable"
    else if (ram >= needs) "workable"
    else "too large"
  }, "")
}

# The model the app suggests, given what was reported. The rule is
# plain: the largest model that is comfortable, or the smallest one in
# the catalog when nothing is.
recommended_model <- function(report) {
  fits <- model_fit(report)
  opts <- model_options()
  comfortable <- which(fits == "comfortable")
  if (length(comfortable) > 0) {
    return(opts[[utils::tail(comfortable, 1)]]$id)
  }
  opts[[1]]$id
}
