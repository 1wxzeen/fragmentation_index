#03 — QC plot + frag-index text using arctools (local time, full days only)
#DEPRECATED: we will rely on arctools package for FI metrics and valid wear-day

suppressPackageStartupMessages({
  require(data.table)
  require(lubridate)
  require(ggplot2)
})

.message <- function(fmt, ...) cat(sprintf(paste0("[03] ", fmt, "\n"), ...))
args <- commandArgs(trailingOnly = TRUE)
get_arg <- function(k, d=NULL){ a<-which(args==paste0("--",k)); if(length(a)==1&&a<length(args)) args[a+1] else d }
usage <- function(){ cat('
Usage:
  Rscript scripts/03_qc_and_frag.r \\
    --outdir out \\
    --id 73557 \\
    [--fi_counts Axis1] \\
    [--tz_local "America/Chicago"]

Reads out/counts_<id>.csv and per_day_wear_<id>.csv, saves:
  - out/qc_<id>.png
  - out/frag_index_<id>.txt (ASTP from arctools)
');}
if (any(args %in% c("-h","--help","help"))) { usage(); quit(save="no") }

outdir    <- get_arg("outdir")
id        <- get_arg("id", "run")
fi_counts <- get_arg("fi_counts", "Axis1")
tz_local  <- get_arg("tz_local", "America/Chicago")
if (is.null(outdir)) stop("--outdir is required")

counts_file <- file.path(outdir, sprintf("counts_%s.csv", id))
pdw_file    <- file.path(outdir, sprintf("per_day_wear_%s.csv", id))
if (!file.exists(counts_file)) stop("Missing ", counts_file)
if (!file.exists(pdw_file))    stop("Missing ", pdw_file)

DT <- fread(counts_file)
if (!inherits(DT$Epoch, "POSIXct")) {
  suppressWarnings(DT[, Epoch := lubridate::ymd_hms(Epoch, tz="UTC")])
}
if ("Epoch_local" %in% names(DT) && !inherits(DT$Epoch_local,"POSIXct")) {
  suppressWarnings(DT[, Epoch_local := lubridate::ymd_hms(Epoch_local, tz=tz_local)])
} else if (!("Epoch_local" %in% names(DT))) {
  DT[, Epoch_local := with_tz(Epoch, tz_local)]
}
if (!(fi_counts %in% names(DT))) stop("counts column not found: ", fi_counts)
DT[, date_local := as.Date(Epoch_local, tz = tz_local)]

# ---- QC plot (minutes per day) ----
PDW <- fread(pdw_file)
p <- ggplot(PDW, aes(x=as.Date(date_local), y=n_minutes)) +
  geom_col(width=0.8) +
  geom_hline(yintercept=1440, linetype=2) +
  geom_hline(yintercept=600,  linetype=3) +
  labs(x="Local date", y="Minutes (non-NA)", title=paste0("Coverage per day: ", id)) +
  theme_minimal(base_size = 12)
qc_png <- file.path(outdir, sprintf("qc_%s.png", id))
ggsave(qc_png, p, width=8, height=4, dpi=150)
.message("Wrote %s", basename(qc_png))

# ---- Frag index via arctools on full local days only ----
if (!requireNamespace("arctools", quietly = TRUE)) {
  writeLines("arctools not installed; frag index unavailable.",
             file.path(outdir, sprintf("frag_index_%s.txt", id)))
  quit(save="no")
}

# keep only full 1440-min days and drop any duplicated timestamps
DT[, has_val := !is.na(get(fi_counts))]
full_days <- DT[, .(n = sum(has_val)), by = date_local][n == 1440, date_local]
sub <- DT[date_local %in% full_days]
setorder(sub, Epoch_local)
d <- diff(as.numeric(sub$Epoch_local))
keep <- c(TRUE, d > 0)
sub <- sub[keep]
if (!nrow(sub)) {
  writeLines("No full local days found; frag index unavailable.",
             file.path(outdir, sprintf("frag_index_%s.txt", id)))
  quit(save="no")
}

vec   <- sub[[fi_counts]]
tsloc <- sub$Epoch_local

expo <- getNamespaceExports("arctools")
afn_name <- if ("activity_stats" %in% expo) "activity_stats" else
            if ("activity.stats" %in% expo) "activity.stats" else
            stop("activity_stats not found")
afn <- get(afn_name, envir=asNamespace("arctools"))
fml <- names(formals(afn))

args1 <- list()
if ("acc" %in% fml) args1$acc <- vec else if (length(fml)>=1 && nzchar(fml[1])) args1[[fml[1]]] <- vec else args1[[1]] <- vec
for (nm in c("acc_ts","acc.ts","ts","time","timestamp","acc_time","accTime")) if (nm %in% fml) { args1[[nm]] <- tslot <- tsloc; break }
for (nm in c("epoch","epoch_sec","epochLength","epoch_len","epochlength")) if (nm %in% fml) { args1[[nm]] <- 60L; break }

res <- try(do.call(afn, args1), silent = TRUE)
if (inherits(res,"try-error")) {
  args2 <- list(vec, tsloc)
  if (length(fml)>=1 && nzchar(fml[1])) names(args2)[1] <- fml[1]
  if (length(fml)>=2 && nzchar(fml[2])) names(args2)[2] <- fml[2]
  res <- try(do.call(afn, args2), silent = TRUE)
}
if (inherits(res,"try-error")) {
  writeLines(paste("arctools failed:", as.character(res)),
             file.path(outdir, sprintf("frag_index_%s.txt", id)))
  quit(save="no")
}

df <- if (is.data.frame(res)) res else if (is.list(res)) as.data.frame(as.list(res)) else as.data.frame(as.list(res))
nms <- tolower(names(df))
# pick an ASTP column, prefer one that matches the chosen counts flavour
pick <- which(grepl("astp", nms))
if (length(pick) > 1) {
  if (tolower(fi_counts)=="axis1") {
    pick <- pick[grepl("axis1|axis_?1", nms[pick])]
    if (!length(pick)) pick <- which(grepl("astp$", nms)) # generic
  } else {
    pick <- pick[grepl("vm|vector|magnitude", nms[pick])]
    if (!length(pick)) pick <- which(grepl("astp$", nms))
  }
}
fi_val <- if (length(pick)) as.numeric(df[[pick[1]]]) else NA_real_

txt <- paste0("ASTP (arctools, ", fi_counts, ", full local days only): ",
              ifelse(is.finite(fi_val), format(fi_val, digits=6), "NA"))
frag_txt <- file.path(outdir, sprintf("frag_index_%s.txt", id))
writeLines(txt, frag_txt)
.message("Wrote %s", basename(frag_txt))
.message("Done.")
