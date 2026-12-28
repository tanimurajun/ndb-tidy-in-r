source("R/render.R")
notebook <- "notebooks/01_data_preparation.qmd"
gfm <- "--gfm" %in% commandArgs(TRUE)
if (file.exists("run-config.rds")) {
  if (gfm) stop("実データの設定があるときは --gfm を使えません")
  render_delivery(notebook, readRDS("run-config.rds"))
} else {
  render_steps(notebook, if (gfm) "gfm" else "html")
}
message("06まで完了しました。")
