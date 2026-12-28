# NDBレセプトから患者ID付きの日別明細を作る


01〜04では、医科外来・入院とDPCの診療行為をそれぞれ日別に整理し、05で縦に連結します。
06では、レセプト共通情報（RE）から通番と患者IDの対応表を作り、日別明細に患者IDを付けます。

## 01　医科外来の結合

公開見本と実データでは形式が違うため、入力に合わせて読み込み、通番数とRE・SIの行数を確認します。

``` r
library(data.table)
```

    Attaching package: 'data.table'

    The following object is masked from 'package:base':

        %notin%

``` r
base_dir <- if (file.exists("R/io.R")) "." else ".."
source(file.path(base_dir, "R/io.R"), encoding = "UTF-8")
config <- file.path(base_dir, "run-config.rds")
if (file.exists(config) && file.exists(file.path(base_dir, "run.R")) &&
    isTRUE(getOption("knitr.in.progress")))
  stop("実データのHTMLはリポジトリのルートで Rscript run.R を実行して作成してください。")
cfg <- if (file.exists(config)) readRDS(config) else
  list(input = "public", output = file.path(base_dir, "data/work"))
stages <- file.path(cfg$output, "stages")
dir.create(stages, recursive = TRUE, showWarnings = FALSE)
save_stage <- function(step, value) saveRDS(value, file.path(stages, paste0(step, ".rds")))

raw <- if (cfg$input == "public") read_public(base_dir) else read_delivery(cfg$folder)
summarize <- function(x) {
  c(通番数 = length(unique(x$re$seq2_no)), RE行数 = nrow(x$re), SI行数 = nrow(x$si))
}
t(sapply(raw[c("outpatient", "inpatient", "dpc")], summarize))
```

               通番数 RE行数 SI行数
    outpatient    158    158   1657
    inpatient     149    149   4881
    dpc           131    150   2351

同じ通番の医療機関情報（IR）とREをSIに結びます。結合後も元の明細と行順を保ちます。

``` r
check_medical <- function(ir, re, si) {
  valid <- function(x) length(x) > 0L && all(!is.na(x) & nzchar(trimws(x)))
  c(
    valid_keys = all(vapply(list(ir$seq2_no, re$seq2_no, si$seq2_no, si$seq1_no),
                            valid, logical(1))),
    unique_ir = !anyDuplicated(ir$seq2_no),
    unique_re = !anyDuplicated(re$seq2_no),
    unique_si = !anyDuplicated(si[c("seq2_no", "seq1_no")]),
    matched_ir = all(si$seq2_no %in% ir$seq2_no),
    matched_re = all(si$seq2_no %in% re$seq2_no)
  )
}

join_medical <- function(ir, re, si) {
  # キーの欠損・重複・対応漏れがあれば、ここで止まる
  checks <- check_medical(ir, re, si)
  if (!all(checks)) stop("Failed: ", paste(names(checks)[!checks], collapse = ", "))

  # 通番でREとIRを引き当てる。SIの行順は変えない
  out <- si
  out$prac_ym <- re$prac_ym[match(si$seq2_no, re$seq2_no)]
  out$req_ym <- ir$req_ym[match(si$seq2_no, ir$seq2_no)]
  out
}

op <- raw$outpatient
joined <- join_medical(op$ir, op$re, op$si)
```

## 02　日別の算定回数

1か月分が1行の明細を、算定した日ごとの行に分けます。日ごとの回数の合計が、月の算定回数と一致することを確認します。

``` r
# One output row per SI line and positive calendar day.
expand_daily <- function(events) {
  day_cols <- sprintf("days%02d_info", 1:31)
  keys <- c("seq2_no", "seq1_no")
  stopifnot(nrow(events) > 0L, !anyNA(events[keys]), !anyDuplicated(events[keys]),
            all(c("prac_act_cd", "req_ym", "prac_ym", "times", day_cols) %in% names(events)))
  # meltすると日の列ごとに積まれるので、元の行番号を持っておく
  x <- as.data.table(events)
  x[, line := .I]
  days <- melt(x, id.vars = "line", measure.vars = day_cols, na.rm = TRUE,
               variable.name = "day", variable.factor = FALSE, value.name = "daily_count")
  if (!all(grepl("^[0-9]+$", c(days$daily_count, x$times)))) stop("Invalid count")
  days[, daily_count := as.integer(daily_count)]
  days <- days[daily_count > 0L]
  setorder(days, line, day)
  totals <- days[, .(count = sum(daily_count)), by = line]
  if (nrow(totals) != nrow(x)) stop("No positive day count")
  # 回数が合わない明細があれば、ここで止まる
  if (any(totals$count != as.numeric(x$times))) stop("Monthly count mismatch")

  # 日は列名（days05_infoなら5日）から取る
  days[, ymd := paste0(x$prac_ym[line], substr(day, 5, 6))]
  days[, service_date := as.Date(ymd, "%Y%m%d")]
  if (days[, anyNA(service_date) || any(format(service_date, "%Y%m%d") != ymd)])
    stop("Invalid service date")
  out <- days[, .(seq2_no = x$seq2_no[line], seq1_no = x$seq1_no[line],
                  prac_act_cd = x$prac_act_cd[line], service_date, daily_count,
                  req_ym = x$req_ym[line])]
  as.data.frame(out)
}

medical_daily <- function(x, joined = join_medical(x$ir, x$re, x$si)) {
  daily <- expand_daily(joined)
  i <- match(daily$seq2_no, x$re$seq2_no)
  daily$re_seq1_no <- x$re$seq1_no[i]
  daily$admission_date <- as.Date(NA_character_)
  if ("admission_ymd" %in% names(x$re)) {
    daily$admission_date <- as.Date(x$re$admission_ymd[i], "%Y%m%d")
    # 入院日より前の算定があれば、ここで止まる
    stopifnot(all(daily$service_date >= daily$admission_date))
  }
  daily$division <- NA_character_
  daily
}

out_days <- medical_daily(op, joined)
data.frame(月別明細 = nrow(joined), 日別明細 = nrow(out_days),
           算定回数 = sum(out_days$daily_count), 同日複数回 = sum(out_days$daily_count > 1))
```

      月別明細 日別明細 算定回数 同日複数回
    1     1657     1859     1866          7

## 03　医科入院

入院が前月以前に始まっていても、算定日には診療年月を使います。入院日より前の算定があれば停止します。

``` r
ip <- raw$inpatient
in_days <- medical_daily(ip)
data.frame(日別明細 = nrow(in_days), 算定回数 = sum(in_days$daily_count))
```

      日別明細 算定回数
    1    25806    26484

## 04　DPCの総括と内訳

DPCでは同じ通番に複数のREが並ぶことがあり、通番だけで結合すると明細が重複します。

### 明細が属する内訳を決める

通番だけでは、明細がどの内訳のものか分かりません。
公開見本では、同じ通番の中で明細の直前にあるREを対応させ（rolling
join）、入退院情報（BU）と照合します。

``` r
dpc <- raw$dpc

dpc_blocks <- function(x) {
  # 通番と行順がそろっているかを確かめる
  pos <- rbindlist(lapply(x, function(a) a[c("seq2_no", "seq1_no")]))
  stopifnot(!anyNA(pos), all(nzchar(trimws(pos$seq2_no))), all(grepl("^[0-9]+$", pos$seq1_no)))
  pos[, seq1_no := as.integer(seq1_no)]
  stopifnot(!anyNA(pos), !anyDuplicated(pos), !anyDuplicated(x$ir$seq2_no),
            setequal(x$re$seq2_no, x$ir$seq2_no))

  # 通番、行順の順に並べる
  re <- x$re[order(x$re$seq2_no, as.integer(x$re$seq1_no)), ]
  # 単独のDPCは区分0、内訳があれば総括1の後に2か3が並ぶ
  lookup <- data.table(seq2_no = re$seq2_no, position = as.integer(re$seq1_no))
  checks <- as.data.table(re)[, .(ok = if (.N == 1L) division == "0" else
    division[1] == "1" && all(division[-1] %in% c("2", "3")) &&
      as.integer(n_parts[1]) == .N - 1L), by = seq2_no]
  stopifnot(all(checks$ok))

  # 同じ通番の中で、直前のREを探す
  locate <- function(a, allowed) {
    detail <- data.table(seq2_no = a$seq2_no, position = as.integer(a$seq1_no))
    index <- lookup[detail, on = .(seq2_no, position), roll = Inf, which = TRUE]
    if (anyNA(index)) stop("No preceding RE in this receipt")
    if (!all(re$division[index] %in% allowed)) stop("Unexpected RE type")
    index
  }
  # 内訳ごとの入退院日を付ける（DPCはBU、医科入院はRE）
  b <- locate(x$bu, c("0", "2"))
  stopifnot(!anyDuplicated(b), setequal(b, which(re$division %in% c("0", "2"))))
  re$start <- re$end <- NA_character_
  re$start[b] <- x$bu$start
  re$end[b] <- x$bu$end
  med <- re$division == "3"
  re$start[med] <- re$admission_ymd[med]
  for (values in list(re$start, re$end)) {
    dates <- values[!is.na(values)]
    stopifnot(all(format(as.Date(dates, "%Y%m%d"), "%Y%m%d") == dates))
  }
  stopifnot(!anyNA(re$start[re$division != "1"]),
            all(is.na(re$end) | re$end >= re$start))
  # SIとCDの各行がどのREに属するかを決める
  re$req_ym <- x$ir$req_ym[match(re$seq2_no, x$ir$seq2_no)]
  si <- locate(x$si, c("0", "2", "3"))
  cd <- locate(x$cd, c("0", "2"))
  stopifnot(all(x$si$si_ym == re$prac_ym[si]), all(x$cd$cd_ym == re$prac_ym[cd]))
  list(re = re, si = si, cd = cd)
}

blocks <- dpc_blocks(dpc)
table(総括区分 = blocks$re$division)
```

    総括区分
      0   1   2   3 
    122   9  15   4 

### 実データでは総括区分番号と照合する

特別抽出データには総括区分番号があるので、行順で決めた対応と一致するかを確かめます。公開見本では実行しません。

``` r
check_divisions <- function(x, blocks) {
  d <- x$dpc
  # 総括区分番号による対応と、行順による対応が一致しなければ止める
  re <- blocks$re
  keys <- c("seq2_no", "rcpt_gnrlz_div_no")
  ids <- function(t) as.data.table(t[keys])
  detail <- ids(re[re$division != "1", ])
  stopifnot(!anyNA(detail), !anyDuplicated(detail),
            identical(ids(d$si), ids(re)[blocks$si]),
            identical(ids(d$cd), ids(re)[blocks$cd]),
            fsetequal(ids(d$bu), ids(re)[re$division %in% c("0", "2")]),
            nrow(ids(x$dx[[2]])[!detail, on = keys]) == 0L)
  invisible(TRUE)
}

if (cfg$input != "public") check_divisions(raw, blocks)
```

### SIとCDを日別に整理する

SIは日別に展開し、コーディング情報（CD）は実施年月日を読みます。同じ診療行為が両方に載ることがあるため、2つの表は別々に残します。

``` r
dpc_daily <- function(x, blocks) {
  re <- blocks$re
  si <- x$si
  si$prac_ym <- re$prac_ym[blocks$si]
  si$req_ym <- re$req_ym[blocks$si]
  daily <- expand_daily(si)
  lines <- data.table(seq2_no = si$seq2_no, seq1_no = si$seq1_no, block = blocks$si)
  daily$block <- lines[as.data.table(daily), on = .(seq2_no, seq1_no), block]
  cd <- x$cd
  cd$block <- blocks$cd
  cd$service_date <- as.Date(cd$date, "%Y%m%d")
  stopifnot(!anyNA(daily$prac_act_cd), !anyNA(cd$item_code),
            all(format(cd$service_date, "%Y%m%d") == cd$date))
  for (a in list(daily, cd)) {
    i <- a$block
    ymd <- format(a$service_date, "%Y%m%d")
    stopifnot(all(ymd >= re$start[i]), all(is.na(re$end[i]) | ymd <= re$end[i]))
  }
  # 日付とコードが一致しても、SIとCDは別々の行のままにする
  add_re <- function(a) {
    a$re_seq1_no <- re$seq1_no[a$block]
    a$division <- re$division[a$block]
    a$admission_date <- as.Date(re$start[a$block], "%Y%m%d")
    a$block <- NULL
    a
  }
  list(si = add_re(daily), cd = add_re(cd))
}

dpc_rows <- dpc_daily(dpc, blocks)
data.frame(SI日別行数 = nrow(dpc_rows$si), CD行数 = nrow(dpc_rows$cd))
```

      SI日別行数 CD行数
    1       6370  19845

## 05　日別明細の統合

外来・入院・DPCのSIを縦に連結し、元の明細と算定日の組が重複していないか確認します。

``` r
parts <- list(outpatient = out_days, inpatient = in_days, dpc = dpc_rows$si)
daily <- rbindlist(parts, use.names = TRUE, idcol = "source_type")
setcolorder(daily, c("source_type", "seq2_no", "re_seq1_no", "division", "seq1_no",
                     "admission_date", "service_date", "prac_act_cd", "daily_count", "req_ym"))
keys <- c("source_type", "seq2_no", "seq1_no", "service_date")
stopifnot(!anyNA(daily[, ..keys]), !anyDuplicated(daily, by = keys))
daily <- as.data.frame(daily)
cd <- dpc_rows$cd
```

統合後の算定回数を通番と明細番号ごとに集計し、元のSIと照合します。

``` r
verify <- function(type) {
  rows <- as.data.table(daily)[source_type == type]
  back <- rows[, .(daily_count = sum(daily_count)), by = .(seq2_no, seq1_no)]
  si <- as.data.table(raw[[type]]$si)[, .(seq2_no, seq1_no, times = as.integer(times))]
  check <- merge(si, back, by = c("seq2_no", "seq1_no"), all = TRUE)
  stopifnot(nrow(check) == nrow(si), !anyNA(check), all(check$times == check$daily_count))
  c(月別明細 = nrow(si), 日別明細 = nrow(rows), 算定回数 = sum(rows$daily_count))
}
t(sapply(c("outpatient", "inpatient", "dpc"), verify))
```

               月別明細 日別明細 算定回数
    outpatient     1657     1859     1866
    inpatient      4881    25806    26484
    dpc            2351     6370     7061

``` r
rows <- list(si = daily, cd = cd)
save_stage("05", rows)
```

## 06　日別明細への患者IDの付与

患者IDにはID5を使います。公開見本にはID5がないため、連結ダミー（DS02）の仮想ID0で代用します。
同じレセプトに複数のREがあっても、通番は1件と数えます。

``` r
receipt_index <- function(med, dpc, id_col = "id5") {
  select_re <- function(x) {
    if (!id_col %in% names(x)) stop("Missing patient ID column: ", id_col)
    data.table(seq2_no = x$seq2_no, patient_id = x[[id_col]], prac_ym = x$prac_ym)
  }
  re <- rbindlist(list(med = select_re(med), dpc = select_re(dpc)), idcol = "source")
  stopifnot(!anyNA(re$seq2_no), all(nzchar(trimws(re$seq2_no))),
            all(grepl("^[0-9]{4}(0[1-9]|1[0-2])$", re$prac_ym)))
  headers <- unique(re)
  # 医科、DPCのそれぞれで、1通番は患者1人・診療月1つ
  stopifnot(!anyDuplicated(headers, by = c("source", "seq2_no")))
  setorder(headers, patient_id, prac_ym, source, seq2_no)
  headers
}

if (cfg$input == "public") {
  ds <- read_ds02(sample_zip(base_dir, "001367569", "b96c3b03bac258f80e2909cd23d2fa17"))
  headers <- receipt_index(ds$med, ds$dpc, id_col = "id0")
} else {
  med <- rbindlist(lapply(list(raw$outpatient$re, raw$inpatient$re), function(re) {
    as.data.table(re)[, .(seq2_no, id5, prac_ym)]
  }))
  headers <- receipt_index(med, raw$dpc$re[raw$dpc$re$division != "1", ])
  save_stage("raw", raw)
}
headers[, .(医科通番数 = sum(source == "med"), DPC通番数 = sum(source == "dpc"),
            患者ID数 = uniqueN(patient_id[nzchar(trimws(patient_id)) & !grepl("^0+$|^9+$", patient_id)], na.rm = TRUE))]
```

       医科通番数 DPC通番数 患者ID数
            <int>     <int>    <int>
    1:       2805        30      100

通番が一意で、明細の種類と算定月が対応表と一致することを確認し、SIとCDにそれぞれ患者IDを付けます。
公開見本では05と06に別のデータを使うため、対応表だけを保存します。

``` r
attach_patient <- function(details, headers, source) {
  stopifnot(!anyDuplicated(headers$seq2_no))
  i <- match(details$seq2_no, headers$seq2_no)
  stopifnot(!anyNA(i), all(headers$source[i] == source),
            all(headers$prac_ym[i] == format(details$service_date, "%Y%m")))
  details$patient_id <- headers$patient_id[i]
  details
}

followup <- list(headers = headers)
if (cfg$input != "public") {
  source_si <- ifelse(rows$si$source_type == "dpc", "dpc", "med")
  followup$si <- attach_patient(rows$si, headers, source_si)
  followup$cd <- attach_patient(rows$cd, headers, "dpc")
  data.frame(SI行数 = nrow(followup$si), CD行数 = nrow(followup$cd))
} else {
  cat("公開見本では対応表の作成までです。日別明細との結合は行いません。")
}
```

    公開見本では対応表の作成までです。日別明細との結合は行いません。

``` r
save_stage("06", followup)
```
