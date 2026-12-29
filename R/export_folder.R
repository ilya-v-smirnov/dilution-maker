# ==============================================================================
# export_folder.R
# Folder for exported Word / Excel files. By default exports are downloaded by
# the browser (usually to Downloads); the user can choose a folder instead and
# the app (running on the user's own computer) writes the files there.
# The choice is kept in data/private/settings.json between sessions.
# ==============================================================================

# Settings file, in the private (user-specific, not in git) part of the data
# folder; PRIVATE_DATA_DIR is defined in mw_database.R
settings_file_path <- function(data_dir) {
  file.path(data_dir, PRIVATE_DATA_DIR, "settings.json")
}

#' Read app settings (a named list; empty if the file is missing or broken)
load_app_settings <- function(data_dir = "data") {
  path <- settings_file_path(data_dir)
  if (!file.exists(path)) return(list())
  s <- tryCatch(jsonlite::read_json(path, simplifyVector = TRUE),
                error = function(e) NULL)
  if (is.list(s)) s else list()
}

#' Write app settings (NULL entries are dropped)
save_app_settings <- function(settings, data_dir = "data") {
  path <- settings_file_path(data_dir)
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  settings <- settings[!vapply(settings, is.null, logical(1))]
  jsonlite::write_json(settings, path, auto_unbox = TRUE, pretty = TRUE)
  invisible(settings)
}

#' Export folder from the settings (NULL = browser downloads)
get_export_dir <- function(data_dir = "data") {
  d <- load_app_settings(data_dir)$export_dir
  if (is.character(d) && length(d) == 1 && nzchar(d)) d else NULL
}

#' Store the export folder (NULL = back to browser downloads)
set_export_dir <- function(dir, data_dir = "data") {
  s <- load_app_settings(data_dir)
  s$export_dir <- dir
  save_app_settings(s, data_dir)
}

#' Why files cannot be saved to `dir` (NULL if they can)
export_dir_problem <- function(dir) {
  if (is.null(dir) || !nzchar(dir)) return(tr("No folder selected."))
  if (!dir.exists(dir)) return(paste(tr("Folder not found:"), dir))
  if (file.access(dir, 2) != 0) return(paste(tr("No permission to write to:"), dir))
  NULL
}

#' Path for a new file in `dir`; never overwrites: "name (2).ext", ...
unique_file_path <- function(dir, filename) {
  path <- file.path(dir, filename)
  if (!file.exists(path)) return(path)
  ext  <- tools::file_ext(filename)
  base <- tools::file_path_sans_ext(filename)
  i <- 2
  repeat {
    path <- file.path(dir, paste0(base, " (", i, ")", if (nzchar(ext)) paste0(".", ext)))
    if (!file.exists(path)) return(path)
    i <- i + 1
  }
}

#' Native "choose folder" dialog on the computer running the app.
#' @return the chosen folder; NULL if cancelled; NA if no dialog is available
choose_directory <- function(default = NULL, caption = tr("Folder for exported files")) {
  start <- if (!is.null(default) && dir.exists(default)) default else path.expand("~")
  sysname <- Sys.info()[["sysname"]]

  if (identical(.Platform$OS.type, "windows")) {
    return(choose_directory_windows(start, caption))
  }
  if (identical(sysname, "Darwin")) {
    script <- sprintf('POSIX path of (choose folder with prompt "%s" default location POSIX file "%s")',
                      caption, gsub('"', '\\\\"', start))
    out <- suppressWarnings(tryCatch(
      system2("osascript", c("-e", shQuote(script)), stdout = TRUE, stderr = FALSE),
      error = function(e) NA_character_))
    if (length(out) == 1 && is.na(out)) return(NA_character_)
    if (!is.null(attr(out, "status")) || length(out) == 0 || !nzchar(out[1])) return(NULL)
    return(sub("/$", "", out[1]))
  }
  if (isTRUE(capabilities("tcltk")) && requireNamespace("tcltk", quietly = TRUE)) {
    d <- tryCatch(tcltk::tk_choose.dir(default = start, caption = caption),
                  error = function(e) NA_character_)
    if (length(d) == 0 || is.na(d) || !nzchar(d)) return(NULL)
    return(d)
  }
  NA_character_
}

# Windows: the folder dialog of Windows Forms, owned by an invisible topmost
# window so that it opens in front of the browser, not behind it. The script
# is passed as -EncodedCommand and the start folder through an environment
# variable, so paths with spaces, quotes or Cyrillic letters are safe.
choose_directory_windows <- function(start, caption) {
  script <- paste(
    "[Console]::OutputEncoding = [System.Text.Encoding]::UTF8",
    "Add-Type -AssemblyName System.Windows.Forms",
    "$owner = New-Object System.Windows.Forms.Form",
    "$owner.TopMost = $true",
    "$owner.ShowInTaskbar = $false",
    "$d = New-Object System.Windows.Forms.FolderBrowserDialog",
    "$d.Description = $env:DILUTION_DIALOG_CAPTION",
    "$d.ShowNewFolderButton = $true",
    "$d.SelectedPath = $env:DILUTION_DIALOG_START",
    "if ($d.ShowDialog($owner) -eq [System.Windows.Forms.DialogResult]::OK) { Write-Output $d.SelectedPath }",
    "$owner.Dispose()",
    sep = "\n")
  encoded <- jsonlite::base64_enc(iconv(script, "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]])
  encoded <- gsub("\\s", "", encoded)

  old <- Sys.getenv(c("DILUTION_DIALOG_START", "DILUTION_DIALOG_CAPTION"), unset = NA)
  Sys.setenv(DILUTION_DIALOG_START = normalizePath(start, winslash = "\\"),
             DILUTION_DIALOG_CAPTION = caption)
  on.exit({
    for (n in names(old)) {
      if (is.na(old[[n]])) Sys.unsetenv(n) else do.call(Sys.setenv, as.list(old[n]))
    }
  }, add = TRUE)

  out <- suppressWarnings(tryCatch(
    system2("powershell.exe",
            c("-NoProfile", "-NonInteractive", "-STA", "-EncodedCommand", encoded),
            stdout = TRUE, stderr = FALSE),
    error = function(e) NULL))
  if (is.null(out)) {
    # PowerShell unavailable: fall back to R's own dialog
    d <- tryCatch(utils::choose.dir(default = start, caption = caption),
                  error = function(e) NA_character_)
    return(if (is.na(d)) NULL else d)
  }
  out <- out[nzchar(trimws(out))]
  if (length(out) == 0) return(NULL)
  path <- trimws(out[length(out)])
  Encoding(path) <- "UTF-8"
  enc2native(path)
}

#' Open a folder in the system file manager
open_folder <- function(dir) {
  if (identical(.Platform$OS.type, "windows")) {
    shell.exec(normalizePath(dir, winslash = "\\"))   # base R on Windows
  } else if (identical(Sys.info()[["sysname"]], "Darwin")) {
    system2("open", shQuote(dir), wait = FALSE)
  } else {
    system2("xdg-open", shQuote(dir), wait = FALSE)
  }
  invisible(dir)
}

#' Short form of a long path for display: first part ... last two folders
short_path <- function(path, max_chars = 60) {
  if (nchar(path) <= max_chars) return(path)
  parts <- strsplit(path, "[/\\\\]")[[1]]
  sep <- if (grepl("\\\\", path)) "\\" else "/"
  if (length(parts) <= 3) return(path)
  paste(c(parts[1], "\u2026", utils::tail(parts, 2)), collapse = sep)
}
