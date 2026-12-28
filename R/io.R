# 先頭の0が落ちないように文字列で読む。列番号はこの公開見本のもの
read_medical <- function(zip_path, setting = c("outpatient", "inpatient")) {
  setting <- match.arg(setting)
  folder <- switch(setting, outpatient = "MED_GAI", inpatient = "MED_INI")
  read_part <- function(part, width, columns) {
    path <- sprintf("%s/SMPL_%s_%s.csv", folder, folder, part)
    x <- read.csv(unz(zip_path, path), header = FALSE, colClasses = "character",
                  na.strings = "", fill = FALSE, check.names = FALSE)
    stopifnot(nrow(x) > 0L, ncol(x) == width, all(x[[5]] == substr(part, 1, 2)))
    setNames(x[unname(columns)], names(columns))
  }

  si_cols <- c(seq1_no = 1, seq2_no = 2, prac_act_cd = 8, times = 11)
  si_cols <- c(si_cols, setNames(18:48, sprintf("days%02d_info", 1:31)))
  re_cols <- c(seq2_no = 2, prac_ym = 12, seq1_no = 1)
  if (setting == "inpatient") re_cols <- c(re_cols, admission_ymd = 16)

  list(
    ir = read_part("IR", 16, c(seq2_no = 2, req_ym = 12)),
    re = read_part("RE", 50, re_cols),
    si = read_part("SI_ANO", 57, si_cols)
  )
}

# 列番号はDPCの公開見本のもの
read_dpc <- function(zip_path) {
  part <- function(name, width, cols) {
    path <- paste0("DPC/SMPL_DPC_", name, ".csv")
    x <- read.csv(unz(zip_path, path), header = FALSE, colClasses = "character",
                  na.strings = "", fill = FALSE, check.names = FALSE)
    stopifnot(nrow(x) > 0, ncol(x) == width, all(x[[5]] == substr(name, 1, 2)))
    cols <- c(seq1_no = 1, seq2_no = 2, cols)
    setNames(x[unname(cols)], names(cols))
  }
  re_cols <- c(prac_ym = 12, admission_ymd = 16, division = 25, n_parts = 26)
  list(
    ir = part("IR", 16, c(req_ym = 12)),
    re = part("RE", 41, re_cols),
    bu = part("BU_ANO", 12, c(start = 7, end = 8)),
    si = part("SI_ANO", 57, c(prac_act_cd = 8, times = 11,
                              setNames(18:48, sprintf("days%02d_info", 1:31)), si_ym = 56)),
    cd = part("CD_ANO2", 17, c(date = 6, item_code = 10, times = 14, cd_ym = 16))
  )
}

sample_zip <- function(root, number, checksum) {
  filename <- paste0(number, ".zip")
  path <- file.path(root, "data", "public", filename)
  if (!file.exists(path)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    download.file(paste0("https://www.mhlw.go.jp/content/12400000/", filename),
                  path, mode = "wb", quiet = TRUE)
  }
  stopifnot(unname(tools::md5sum(path)) == checksum)
  path
}

read_ds02 <- function(path) {
  # ZIP内の日本語フォルダ名は文字化けするので、英数字のファイル名だけで展開する
  folder <- tempfile("ds02-")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  zip::unzip(path, exdir = folder, junkpaths = TRUE, overwrite = TRUE)
  read_re <- function(name) {
    file <- file.path(folder, paste0(name, "_100_ds02.csv"))
    x <- read.csv(file, colClasses = "character", na.strings = "")
    stopifnot(nrow(x) > 0, !anyNA(x$id0), all(nzchar(trimws(x$id0))),
              all(x$recIdentInfo == "RE"))
    data.frame(seq2_no = x$seq2No, id0 = x$id0, prac_ym = x$pracYyyymm)
  }
  list(med = read_re("RIRE"), dpc = read_re("RDRE"))
}

read_record <- function(folder, type, record) {
  files <- list.files(file.path(folder, type, record), pattern = "[.]csv$", full.names = TRUE)
  if (!length(files)) stop("Missing ", type, "/", record)
  as.data.frame(rbindlist(lapply(files, function(path) {
    x <- fread(path, colClasses = "character", na.strings = "")
    stopifnot(all(c("seq1_no","seq2_no","rec_ident_info","prac_ym") %in% names(x)),
              nrow(x) > 0, all(x$rec_ident_info == record),
              all(x$prac_ym == substr(basename(path),1,6)))
    x
  }), use.names = TRUE))
}

read_delivery <- function(folder) {
  parts <- function(type, records) {
    setNames(lapply(records, function(r) read_record(folder, type, r)), tolower(records))
  }
  med <- parts("MED", c("IR","RE","SI","SY"))
  dpc <- parts("DPC", c("IR","RE","SI","BU","CD","SB"))
  for (x in list(med, dpc)) {
    stopifnot(!anyDuplicated(x$ir$seq2_no), setequal(x$ir$seq2_no, x$re$seq2_no))
    for (part in x) stopifnot(all(part$prac_ym == x$ir$prac_ym[match(part$seq2_no, x$ir$seq2_no)]))
  }
  stopifnot(!anyDuplicated(c(med$ir$seq2_no, dpc$ir$seq2_no)), !anyDuplicated(med$re$seq2_no))
  medical <- function(admitted) {
    ids <- med$re$seq2_no[!is.na(med$re$hostz_ymd) == admitted]
    x <- lapply(med[c("ir","re","si")], function(t) t[t$seq2_no %in% ids, , drop = FALSE])
    if (!admitted) x$re$hostz_ymd <- NULL else x$re$admission_ymd <- x$re$hostz_ymd
    x
  }
  dx <- list(med$sy, dpc$sb)
  dpc$sb <- NULL
  dpc$re <- transform(dpc$re, admission_ymd = hostz_ymd, division = rcpt_gnrlz_div,
                      n_parts = detl_info_num)
  dpc$bu <- transform(dpc$bu, start = this_hostz_ymd, end = this_dschg_ymd)
  dpc$si$si_ym <- dpc$si$prac_ym
  dpc$cd <- transform(dpc$cd, date = oprtn_ymd, item_code = rcpt_comp_sys_rec, cd_ym = prac_ym)
  list(outpatient = medical(FALSE), inpatient = medical(TRUE), dpc = dpc, dx = dx)
}

read_public <- function(root) {
  op <- sample_zip(root, "001115188", "2e70468e117a5e4e99966ff71a82898d")
  ip <- sample_zip(root, "001115220", "9267788c40bfd0e911d795f300827e8f")
  dp <- sample_zip(root, "001115232", "1bcb7fbee5fb1d8e1365f7ff1d5c77a0")
  list(outpatient = read_medical(op), inpatient = read_medical(ip, "inpatient"),
       dpc = read_dpc(dp))
}
