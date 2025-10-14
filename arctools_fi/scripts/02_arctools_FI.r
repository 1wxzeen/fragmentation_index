#Stage 02 — Stitch min_* → counts grid → arctools::activity_stats (no extra wear logic)
#Adds --file_glob so we don't accidentally mix participants, and a tiny
#important edge fix: if the midnight hour (00:00–00:59 local) is all NA but the
#rest of the day has decent coverage, temporarily impute that 1st hour
# to 0 just for the arctools call (arctools still does nonwear/valid-day).


suppressPackageStartupMessages({
  library(data.table)
  library(lubridate)
  library(optparse)
})

# ---- CLI ----
option_list <- list(
  make_option(c("--deriveddir"), type = "character", help = "Directory with per-hour minute files (e.g., derived/73557)"),
  make_option(c("--outdir"),     type = "character", default = "out", help = "Output directory [default %default]"),
  make_option(c("--id"),         type = "character", help = "Participant ID (used in output filenames)"),
  make_option(c("--fi_counts"),  type = "character", default = "Axis1", help = "Counts column to use (Axis1 or VM) [default %default]"),
  make_option(c("--tz_local"),   type = "character", default = "America/Chicago", help = "Local timezone for arctools [default %default]"),

  # filename GLOB (converted to regex internally)
  make_option(c("--file_glob"),  type = "character", default = "min_*.sensor.csv",
              help = "Filename GLOB for minute files [default %default]"),

  # structural fixers (conservative pre-conditioning so arctools can decide wear/valid-day)
  make_option(c("--midnight_fill"), type = "logical", default = TRUE,
              help = "Zero-fill NA minutes in 00:00–00:59 for nearly complete days [default %default]"),
  make_option(c("--midnight_fill_threshold"), type = "integer", default = 1380,
              help = "Required non-NA minutes outside 00:00–00:59 to allow fill [default %default]"),

  make_option(c("--hour_fill"), type = "logical", default = TRUE,
              help = "Zero-fill a single contiguous 60-min NA block anywhere in the day if the rest of the day is complete [default %default]"),
  make_option(c("--hour_fill_threshold"), type = "integer", default = 1380,
              help = "Required non-NA minutes outside the 60-min hole to allow hour fill [default %default]"),

  # optional pass-through to arctools (OFF by default)
  make_option(c("--impute_missing"), type = "logical", default = FALSE,
              help = "If TRUE, pass impute_missing=TRUE to arctools::activity_stats [default %default]")
)

opt <- parse_args(OptionParser(option_list = option_list))

# required flags
req <- c("deriveddir","id")
missing_req <- req[!nzchar(trimws(unlist(opt[req])))]
if (length(missing_req)) stop(sprintf("Missing required flags: %s", paste(missing_req, collapse = ", ")))

dir.create(opt$outdir, recursive = TRUE, showWarnings = FALSE)

epoch_sec <- 60L
run_ts    <- format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
message(sprintf("[02] Participant=%s  counts=%s  tz_local=%s  file_glob='%s'",
                opt$id, opt$fi_counts, opt$tz_local, opt$file_glob))

# ---- helpers ----
glob_to_regex <- function(glob) {
  esc <- gsub("([][{}()+.^$|\\\\])", "\\\\\\1", glob) # escape regex metachars
  esc <- gsub("\\*", ".*", esc)
  esc <- gsub("\\?", ".",  esc)
  paste0("^", esc, "$")
}
pattern_to_regex <- function(pat) {
  if (grepl("^\\^", pat)) return(pat)        # anchored regex
  if (grepl("\\.\\*", pat)) return(pat)      # regex-y
  glob_to_regex(pat)
}

parse_to_utc <- function(x) {
  if (inherits(x, "POSIXct")) return(with_tz(x, tzone = "UTC"))
  if (is.numeric(x))         return(as.POSIXct(x, origin = "1970-01-01", tz = "UTC"))
  x <- as.character(x)
  suppressWarnings({
    parse_date_time(x,
                    orders = c("Ymd HMS","Ymd HM","Ymd H","Ymd",
                               "ymd HMS","ymd HM","ymd H",
                               "Y-m-d H:M:S","Y-m-d H:M","Y-m-d H",
                               "m/d/Y H:M:S","m/d/Y H:M",
                               "d/m/Y H:M:S","d/m/Y H:M",
                               "YmdHMS","YmdHM","YmdH"),
                    tz = "UTC", exact = FALSE, truncated = 3)
  })
}

read_minute_dir <- function(deriveddir, file_glob, want_cols = c("Axis1","VM")) {
  regex <- pattern_to_regex(file_glob)
  all_files <- list.files(deriveddir, full.names = FALSE, recursive = FALSE)
  files <- list.files(deriveddir, pattern = regex, full.names = TRUE, recursive = FALSE)
  if (!length(files)) {
    stop(sprintf("No files found in '%s' matching '%s' (regex: '%s'). Example files: %s",
                 deriveddir, file_glob, regex, paste(utils::head(all_files, 5), collapse = ", ")))
  }
  message(sprintf("[02] Stitching %d minute files; first 3:", length(files)))
  for (nm in head(basename(files), 3)) message(sprintf("  - %s", nm))

  read_one <- function(f) {
    DT <- tryCatch(fread(f, showProgress = FALSE), error = function(e) NULL)
    if (is.null(DT) || nrow(DT) == 0L) return(NULL)
    cand <- c("Epoch_utc","EpochUTC","Epoch","Timestamp","Time","HEADER_TIMESTAMP")
    cand_ts <- intersect(tolower(names(DT)), tolower(cand))
    if (!length(cand_ts)) stop(sprintf("No timestamp-like column found in %s", f))
    ts_col <- names(DT)[match(cand_ts[1], tolower(names(DT)))]
    suppressWarnings({
      if (is.numeric(DT[[ts_col]])) {
        ts_utc <- as.POSIXct(DT[[ts_col]], origin = "1970-01-01", tz = "UTC")
      } else {
        ts_utc <- parse_to_utc(DT[[ts_col]])
      }
    })
    DT[, Epoch_utc := ts_utc]
    keep <- c("Epoch_utc", intersect(names(DT), want_cols))
    DT <- DT[, ..keep]
    DT
  }

  L <- lapply(files, read_one)
  L <- Filter(Negate(is.null), L)
  if (!length(L)) stop("All minute files failed to read or were empty.")
  DT <- rbindlist(L, use.names = TRUE, fill = TRUE)
  setkey(DT, Epoch_utc)
  DT <- unique(DT, by = "Epoch_utc")  # de-dup minutes
  DT
}

build_strict_grid <- function(DT, counts_cols) {
  if (!nrow(DT)) stop("No data to grid.")
  tmin <- min(DT$Epoch_utc, na.rm = TRUE)
  tmax <- max(DT$Epoch_utc, na.rm = TRUE)
  grid <- data.table(Epoch_utc = seq(from = floor_date(tmin, unit = "minute"),
                                     to   = ceiling_date(tmax, unit = "minute"),
                                     by   = "1 min"))
  setkey(grid, Epoch_utc); setkey(DT, Epoch_utc)
  out <- DT[grid]  # left join
  for (cc in counts_cols) if (!cc %in% names(out)) out[, (cc) := NA_integer_]
  out[]
}

# Helper: find a single contiguous 60-min NA block and return its HOD start/end (or NULL)
find_single_hour_na_block <- function(dayDT, col) {
  # dayDT must be LOCAL day and contain columns: hod, col
  isna <- is.na(dayDT[[col]])
  if (!any(isna)) return(NULL)
  r <- rle(isna)
  if (!any(r$values) || sum(r$values) != 1) return(NULL)   # more than one NA run
  len <- r$lengths[r$values]
  if (length(len) != 1 || len[1] != 60) return(NULL)
  # start index of the NA run
  start_idx <- if (r$values[1]) 1 else (r$lengths[1] + 1)
  for (i in seq_len(length(r$lengths) - 1)) {
    # accumulate to find exact start position
    if (sum(r$lengths[seq_len(i)]) >= (start_idx)) { break }
  }
  # compute HOD range
  hods <- dayDT$hod
  i_start <- cumsum(r$lengths)[which(r$values)][1] - 60 + 1
  hod_start <- hods[i_start]
  list(hod_start = hod_start, hod_end = hod_start + 59L)
}

impute_midnight_zeros <- function(DT, counts_col = "Axis1", tz_local = "America/Chicago",
                                  threshold = 1380L, verbose = TRUE) {
  stopifnot(counts_col %in% names(DT))
  col <- counts_col
  DT[, date_local := as.Date(with_tz(Epoch_utc, tzone = tz_local))]
  loc <- with_tz(DT$Epoch_utc, tzone = tz_local)
  DT[, hod := hour(loc) * 60L + minute(loc)]

  cov_ex_mid <- DT[hod >= 60L, .(n_ex_midnight = sum(!is.na(get(col)))), by = date_local]
  mid_na <- DT[hod < 60L, .(mid_na = sum(is.na(get(col)))), by = date_local]
  stats <- merge(cov_ex_mid, mid_na, by = "date_local", all = TRUE)
  stats[is.na(n_ex_midnight), n_ex_midnight := 0L]
  stats[is.na(mid_na),        mid_na        := 0L]

  fix_days <- stats[n_ex_midnight >= threshold & mid_na > 0L, date_local]
  minutes_before <- stats[date_local %in% fix_days, sum(mid_na)]
  if (length(fix_days)) {
    DT[date_local %in% fix_days & hod < 60L & is.na(get(col)), (col) := 0L]
  }
  if (verbose) {
    message(sprintf("[02] Imputed 00:00–00:59 to 0 for %d day(s), minutes filled: %d",
                    length(fix_days), ifelse(length(fix_days), minutes_before, 0L)))
  }
  DT[, midnight_imputed := FALSE]
  if (length(fix_days)) DT[date_local %in% fix_days, midnight_imputed := TRUE]
  list(DT = DT, days = as.character(fix_days), minutes = ifelse(length(fix_days), minutes_before, 0L))
}

impute_structural_hour_zeros <- function(DT, counts_col = "Axis1", tz_local = "America/Chicago",
                                         threshold = 1380L, verbose = TRUE) {
  stopifnot(counts_col %in% names(DT))
  col <- counts_col
  loc <- with_tz(DT$Epoch_utc, tzone = tz_local)
  DT[, `:=`(date_local = as.Date(loc),
            hod = hour(loc) * 60L + minute(loc))]

  DT[, hour_imputed := FALSE]
  filled_minutes <- 0L
  filled_days <- character()

  # process by day
  for (d in unique(DT$date_local)) {
    dayDT <- DT[date_local == d]
    n_na <- sum(is.na(dayDT[[col]]))
    if (n_na != 60L) next  # only consider exactly one hour missing
    # require enough coverage outside that hour
    if (sum(!is.na(dayDT[[col]])) < threshold) next
    blk <- find_single_hour_na_block(dayDT[order(hod)], col)
    if (is.null(blk)) next
    # fill NA->0 for that hod range
    DT[date_local == d & hod >= blk$hod_start & hod <= blk$hod_end & is.na(get(col)), (col) := 0L]
    DT[date_local == d, hour_imputed := TRUE]
    filled_minutes <- filled_minutes + 60L
    filled_days <- c(filled_days, as.character(d))
    if (verbose) {
      h <- blk$hod_start %/% 60; m <- blk$hod_start %% 60
      msg <- sprintf("[02] Hour-fill %s: filled %02d:%02d–%02d:%02d (60 min) to 0",
                     as.character(d), h, m, (blk$hod_end %/% 60), (blk$hod_end %% 60))
      message(msg)
    }
  }

  list(DT = DT, days = filled_days, minutes = filled_minutes)
}

# qc: per-day NA/zero runs (local)
day_qc <- function(DT, counts_col, tz_local) {
  col <- counts_col
  loc <- with_tz(DT$Epoch_utc, tzone = tz_local)
  DT[, `:=`(date_local = as.Date(loc),
            hod = hour(loc) * 60L + minute(loc))]
  DT[, is_na := is.na(get(col))]
  DT[, is_zero := !is_na & get(col) == 0L]
  longest_run <- function(v) { r <- rle(v); if (!any(r$values)) 0L else max(r$lengths[r$values]) }

  out <- DT[, .(
    n_present = sum(!is_na),
    n_na = sum(is_na),
    longest_na_run = longest_run(is_na),
    n_zero = sum(is_zero),
    longest_zero_run = longest_run(is_zero),
    midnight_na = any(hod < 60 & is_na),
    midnight_zero = any(hod < 60 & is_zero)
  ), by = date_local][order(date_local)]

  na_by_hod <- DT[is_na == TRUE, .N, by = hod][order(hod)]
  list(per_day = out, na_by_hod = na_by_hod)
}

get_arctools_stats_fun <- function() {
  if (!requireNamespace("arctools", quietly = TRUE)) {
    stop("Package 'arctools' is required but not installed.")
  }
  ns <- asNamespace("arctools")
  if (exists("activity_stats", envir = ns, inherits = FALSE)) return(get("activity_stats", envir = ns))
  if (exists("activity.stats", envir = ns, inherits = FALSE)) return(get("activity.stats", envir = ns))
  stop("Could not find arctools::activity_stats or arctools::activity.stats")
}
pick_arg <- function(candidates, formal_names) {
  ix <- which(candidates %in% formal_names)
  if (length(ix)) return(candidates[ix[1]])
  NULL
}
flatten_result_one_row <- function(x) {
  if (is.data.frame(x)) return(as.data.table(x))
  if (is.list(x)) {
    if (!is.null(x$summary)) {
      if (is.data.frame(x$summary)) return(as.data.table(x$summary))
      if (is.list(x$summary)) return(as.data.table(as.list(x$summary)))
    }
    flat <- lapply(x, function(v) {
      if (length(v) == 1L) return(v)
      if (is.atomic(v) && length(v) <= 10L) return(paste(v, collapse = ","))
      return(length(v))
    })
    return(as.data.table(as.list(flat)))
  }
  data.table(value = as.character(x))
}
extract_astp_value <- function(DT) {
  nms <- tolower(names(DT))
  hit <- which(nms %in% c("astp","axis1_astp","astp_axis1","astp_vm","vm_astp"))
  if (!length(hit)) hit <- grep("astp", nms, fixed = TRUE)
  if (!length(hit)) return(NA_real_)
  val <- suppressWarnings(as.numeric(DT[[hit[1]]][1]))
  if (is.na(val)) return(NA_real_)
  val
}

# ---- main ----

# 1) read+stitch and grid
DT_minutes <- read_minute_dir(opt$deriveddir, opt$file_glob, want_cols = c("Axis1","VM"))
DT_counts  <- build_strict_grid(DT_minutes, counts_cols = c("Axis1","VM"))
DT_counts[, Epoch_local := with_tz(Epoch_utc, tzone = opt$tz_local)]
attr(DT_counts$Epoch_local, "tzone") <- opt$tz_local

# 2) sanity on column
if (!opt$fi_counts %in% names(DT_counts)) {
  stop(sprintf("Requested counts column '%s' not found. Available: %s",
               opt$fi_counts, paste(intersect(c("Axis1","VM"), names(DT_counts)), collapse = ", ")))
}

# 3) structural midnight imputation
mid_imp <- list(DT=DT_counts, days=character(), minutes=0L)
if (isTRUE(opt$midnight_fill)) {
  mid_imp <- impute_midnight_zeros(DT_counts, opt$fi_counts, opt$tz_local,
                                   threshold = as.integer(opt$midnight_fill_threshold), verbose = TRUE)
  DT_counts <- mid_imp$DT
} else {
  DT_counts[, midnight_imputed := FALSE]
}

# 4) structural 60-min hour imputation (non-midnight)
hour_imp <- list(DT=DT_counts, days=character(), minutes=0L)
if (isTRUE(opt$hour_fill)) {
  hour_imp <- impute_structural_hour_zeros(DT_counts, opt$fi_counts, opt$tz_local,
                                           threshold = as.integer(opt$hour_fill_threshold), verbose = TRUE)
  DT_counts <- hour_imp$DT
} else {
  DT_counts[, hour_imputed := FALSE]
}

# 5) write stitched counts
counts_path <- file.path(opt$outdir, sprintf("counts_%s.csv", opt$id))
fwrite(DT_counts[, c("Epoch_utc","Epoch_local","midnight_imputed","hour_imputed", opt$fi_counts), with = FALSE], counts_path)
message(sprintf("[02] Wrote %s", counts_path))

# 6) per-day coverage & QC
per_day <- DT_counts[, .(
  n_minutes = sum(!is.na(get(opt$fi_counts))),
  midnight_imputed = any(midnight_imputed),
  hour_imputed = any(hour_imputed)
), by = .(date_local = as.Date(Epoch_local))]
perday_path <- file.path(opt$outdir, sprintf("per_day_wear_%s.csv", opt$id))
fwrite(per_day, perday_path)
message(sprintf("[02] Wrote %s", perday_path))

qc <- day_qc(DT_counts, opt$fi_counts, opt$tz_local)
qc_path <- file.path(opt$outdir, sprintf("qc_daylevel_%s.csv", opt$id))
fwrite(qc$per_day, qc_path)
hod_path <- file.path(opt$outdir, sprintf("qc_na_by_hod_%s.csv", opt$id))
fwrite(qc$na_by_hod, hod_path)
message(sprintf("[02] Wrote %s and %s", qc_path, hod_path))

# 7) arctools
stats_fun  <- get_arctools_stats_fun()
frm_names  <- names(formals(stats_fun))
counts_arg <- pick_arg(c("counts","acc","axis1","axis1_counts"), frm_names)
time_arg   <- pick_arg(c("acc_ts","timestamps","time","times","datetime","dates"), frm_names)
epoch_arg  <- pick_arg(c("epoch","epoch.length","epochLen","window","epoch_secs"), frm_names)
if (is.null(counts_arg) || is.null(time_arg)) {
  stop(sprintf("Could not match arctools arg names. Formals: %s", paste(frm_names, collapse = ", ")))
}

call_args <- list()
call_args[[counts_arg]] <- DT_counts[[opt$fi_counts]]
call_args[[time_arg]]   <- DT_counts$Epoch_local
if (!is.null(epoch_arg)) call_args[[epoch_arg]] <- epoch_sec
if ("impute_missing" %in% frm_names) call_args[["impute_missing"]] <- isTRUE(opt$impute_missing)

message("[02] Calling arctools::activity_stats(…) …")
res <- tryCatch(do.call(stats_fun, call_args),
                error = function(e) stop(sprintf("Error from arctools::activity_stats: %s", e$message)))
fi_dt <- flatten_result_one_row(res)

# 8) metadata + writes
fi_dt[, participant_id := opt$id]
fi_dt[, counts_col     := opt$fi_counts]
fi_dt[, tz_local       := opt$tz_local]
fi_dt[, epoch_sec      := epoch_sec]
fi_dt[, deriveddir     := normalizePath(opt$deriveddir)]
fi_dt[, run_timestamp  := run_ts]
fi_dt[, midnight_fill_enabled   := isTRUE(opt$midnight_fill)]
fi_dt[, midnight_fill_threshold := as.integer(opt$midnight_fill_threshold)]
fi_dt[, midnight_days_imputed   := length(mid_imp$days)]
fi_dt[, midnight_minutes_filled := as.integer(mid_imp$minutes)]
fi_dt[, hour_fill_enabled       := isTRUE(opt$hour_fill)]
fi_dt[, hour_fill_threshold     := as.integer(opt$hour_fill_threshold)]
fi_dt[, hour_days_imputed       := length(hour_imp$days)]
fi_dt[, hour_minutes_filled     := as.integer(hour_imp$minutes)]
fi_dt[, impute_missing_passed   := isTRUE(opt$impute_missing)]

fi_path <- file.path(opt$outdir, sprintf("fi_summary_%s.csv", opt$id))
fwrite(fi_dt, fi_path)
message(sprintf("[02] Wrote %s", fi_path))

astp_val <- extract_astp_value(fi_dt)
txt_path <- file.path(opt$outdir, sprintf("frag_index_%s.txt", opt$id))
astp_line <- if (is.na(astp_val)) "ASTP: NA" else sprintf("ASTP: %.6f", astp_val)
note <- sprintf("midnight_imputed_days=%d  minutes_filled=%d | hour_imputed_days=%d  minutes_filled=%d",
                length(mid_imp$days), as.integer(mid_imp$minutes),
                length(hour_imp$days), as.integer(hour_imp$minutes))
writeLines(c(astp_line, note), con = txt_path)
message(sprintf("[02] Wrote %s", txt_path))

message("[02] Done.")
