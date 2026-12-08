# Security

## What Causality is exposed to

Causality is a Shiny application that runs on your own computer. It reads a
data file you choose, computes every statistic locally, and can optionally
talk to a language model running on the same machine. Three things reach it
from outside its own code: the contents of an uploaded file, the settings a
reader types, and, if one is set up, the answer a local model sends back.

## What the code does about it

**Uploaded files are data, never code.** Column names come from the file, so
they are treated as untrusted text everywhere they go.

- Model formulas are built from symbols with `as.name()`, never parsed from
  text, so a column named like a function call is only ever looked up and never
  run. The exported R script builds its formulas the same way, writes every
  column name as an escaped string literal, and accepts only finite numbers for
  settings. The test suites upload headers written as R code, run every design
  on them, source the exported script, and check that nothing executed.
- R data files (`.rds`, `.RData`) are refused, because opening one can run code
  stored inside it. CSV, tab separated, Excel, SPSS, Stata, and SAS files are
  read with readr, readxl, and haven, which parse data only.
- Uploads are capped at 50 MB before they reach R.
- Every value from a file reaches the page through Shiny's escaping or through
  `textContent` in the browser code. Nothing from a file is inserted as markup.

**Settings are checked for shape before they are used or stored.** The model
address must be a plain `http` or `https` address, and the model name must look
like a model name, before either is handed to curl or to another program. The
palette and theme must be one of the known values. Preferences live in the
configuration folder R provides for this app, and a damaged file falls back to
defaults.

**The local model is optional, local, and fenced.** It receives only the
finished sentences of a result, never the uploaded data. Its answer is shown
beneath the computed reading as plain text, split into paragraphs, and can
never change a number. If the address in Settings names another computer, the
app says so before anything is sent there.

**Setting up the model acts only for someone at the computer.** Downloading
the runtime, starting it, reading the hardware report, and removing models are
refused when the session arrives over a network or through a proxy, judged from
the socket rather than from anything the page sends. The managed download is
checked against the checksum the vendor publishes before it is opened, its
archive is checked for paths and links that would land outside its own folder,
and it installs nothing outside this app's data folder. Model names passed to
the runtime are validated and quoted for the shell.

**Nothing else leaves the machine.** The fonts ship inside the app, so opening
it contacts no font service, and there is no analytics, account, or update
check.

**The release pipeline is locked down.** Every GitHub Action is pinned to a full
commit, workflows read the repository unless they publish, Dependabot watches
the pins, and a release is created as a draft that a person publishes by hand.

## Reporting a problem

Open a private security advisory through the repository, or a normal issue if
the problem is not sensitive. Please include the version, what you did, and
what you saw.

## Scope

In scope: anything that lets an uploaded file run code, reach the page as
markup, or change a computed statistic; anything that lets a model's answer
change a number; and anything that lets someone other than the person at the
computer download, start, or remove the model runtime. Out of scope: Ollama
itself, which is reported to its own maintainers, and anything that requires an
attacker to already be running code on the same machine.
