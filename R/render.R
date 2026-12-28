render_steps <- function(files, format = "html") {
  bin <- Sys.getenv("RSTUDIO_QUARTO")
  candidates <- c(Sys.which("quarto"), if (nzchar(bin)) file.path(bin, "quarto"),
                  "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/quarto")
  quarto <- unname(candidates[file.exists(candidates)][1])
  if (is.na(quarto)) stop("Quarto CLI not found")
  cwd <- getwd()
  on.exit(setwd(cwd))
  files <- normalizePath(files, mustWork = TRUE)
  for (path in files) {
    setwd(dirname(path))
    message("Rendering ", basename(path))
    args <- c("render", shQuote(basename(path)), "--to", format)
    if (format == "gfm") args <- c(args, "--output", sub("[.]qmd$", "_results.md", basename(path)))
    log <- system2(quarto, args, stdout = TRUE, stderr = TRUE)
    if (!is.null(attr(log, "status"))) stop(paste(log, collapse = "\n"))
  }
}

render_delivery <- function(notebook, cfg) {
  cfg$folder <- normalizePath(cfg$folder, mustWork = TRUE)
  stopifnot(is.character(cfg$output), length(cfg$output) == 1L, !is.na(cfg$output), nzchar(cfg$output))
  dir.create(cfg$output, recursive = TRUE, showWarnings = FALSE)
  cfg$output <- normalizePath(cfg$output, mustWork = TRUE)
  reports <- file.path(cfg$output, "reports")
  paths <- c(cfg$output, reports, file.path(cfg$output, "stages"))
  if (any(startsWith(paste0(normalizePath(paths, mustWork = FALSE), "/"), paste0(normalizePath("."), "/"))))
    stop("出力先はリポジトリの外に指定してください。")
  dir.create(reports, showWarnings = FALSE)

  # Render outside the repository, including Quarto's intermediate files.
  work <- tempfile("render-", tmpdir = reports)
  if (!dir.create(work)) stop("作業フォルダを作成できません。")
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  stopifnot(dir.create(file.path(work, "notebooks")),
            file.copy("R", work, recursive = TRUE),
            file.copy(notebook, file.path(work, notebook)))
  saveRDS(cfg, file.path(work, "run-config.rds"))
  render_steps(file.path(work, notebook))
  html <- sub("[.]qmd$", ".html", notebook)
  stopifnot(file.copy(file.path(work, html), reports, overwrite = TRUE))
}
