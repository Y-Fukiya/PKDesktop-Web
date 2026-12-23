# Joins the unchanged local calculation to the page. Also used to build the reference answers.
# auc_to adds the AUC from 0 to that time while every other value still uses all samples.
web_nca <- function(data, specification, auc_to = NULL) {
  s <- desktop_nca_specification(data, specification)
  before <- desktop_nca_preflight(data, s)
  value <- pkapp_nca(data, specification)
  d <- value$data
  lines <- desktop_nca_public_warnings(value)
  if (!is.null(auc_to)) {
    part <- specification; part[c("dose", "derived_parameters", "end_tolerance_h")] <- NULL
    part$terminal_method <- "none"; part$end <- auc_to; part$include_aucint <- TRUE
    part <- pkapp_nca(data, part); extra <- part$data[part$data$PARAMCD == "AUCINT", , drop = FALSE]
    pk_assert(setequal(names(extra), names(d)) && nrow(extra) > 0L, "指定時刻までのAUCを追加できません。")
    d <- rbind(d, extra[names(d)]); rownames(d) <- NULL
    more <- desktop_nca_public_warnings(part); lines <- c(lines, more[grepl("：AUCINT", more, fixed = TRUE)])
  }
  by <- as.character(unlist(s$groups))
  strata <- if (length(by)) split(d, lapply(d[by], function(x) factor(x, unique(x))), drop = TRUE) else list(d)
  overall <- do.call(rbind, lapply(strata, function(part) do.call(rbind, lapply(unique(part$PARAMCD), function(code) {
    rows <- part[part$PARAMCD == code, , drop = FALSE]
    summary <- desktop_explore_summary(rows, id = s$id, overall = TRUE)[1L, ]
    first <- rows[1L, by, drop = FALSE]; first[] <- lapply(first, as.character); rownames(first) <- NULL # still one row without groups
    cbind(first, data.frame(PARAMCD = code, UNIT = rows$AVALU[1L]), summary[c("N", "平均", "SD", "算術CV%", "幾何平均", "幾何CV%", "中央値", "最小", "最大")])
  }))))
  rownames(overall) <- NULL
  # The local app's own wording; the leading "ID=... / ..." becomes its own column.
  text <- unique(as.character(lines))
  own <- startsWith(text, paste0(s$id, "="))
  notes <- data.frame(ID = ifelse(own, sub("^[^=]+=(.*?)( / |：).*$", "\\1", text, perl = TRUE), ""), PROFILE = ifelse(own, sub("：.*$", "", text), ""), TEXT = ifelse(own, sub("^.*?：", "", text, perl = TRUE), text))
  text_or <- function(x) if (length(x)) paste(vapply(unlist(x), desktop_nca_diagnostic_label, ""), collapse = "、") else ""
  keys <- c(s$id, unlist(s$groups))
  terminal <- do.call(rbind, lapply(value$trace$groups, function(g) {
    fit <- g$terminal$selected; x <- fit$diagnostics; number <- function(v) if (is.null(v)) NA_real_ else as.numeric(v)
    cbind(as.data.frame(lapply(g$identity[keys], as.character), col.names = keys, check.names = FALSE, optional = TRUE),
      data.frame(LZ_N = number(fit$n_points), LZ_START_H = number(fit$start_h), LZ_END_H = number(fit$end_h), LZ_R2 = number(x$r.squared), LZ_ADJ_R2 = number(x$adj.r.squared),
        LZ_SPAN = number(x$span.ratio), LZ_LOG_INTERCEPT = number(x$intercept), LZ_SLOPE = number(x$slope), LZ_ISSUE = text_or(unique(c(g$terminal$reason, g$terminal$quality_reasons)))))
  }))
  # The two samples behind a back-extrapolated C0; the columns exist only with that method.
  if (identical(s$c0_method, "backextrap")) terminal <- cbind(terminal, do.call(rbind, lapply(value$trace$groups, function(g) {
    x <- g$c0_extrapolation; at <- if (is.null(x)) c(NA_real_, NA_real_) else as.numeric(x$time_h)
    data.frame(C0_FROM_H = at[1L], C0_TO_H = at[2L], C0_SLOPE = if (is.null(x)) NA_real_ else as.numeric(x$slope))
  })))
  # BLQ samples with quantified samples on both sides matter most when BLQ counts as zero.
  audit <- value$trace$rows
  between <- do.call(rbind, lapply(value$trace$groups, function(g) {
    own <- audit[audit$PROFILE == g$profile & !audit$IMPUTED, , drop = FALSE]; seen <- own$TIME_H[which(own$QUANTIFIABLE & !own$BLQ)]
    at <- if (length(seen)) own$TIME_H[which(own$BLQ & own$TIME_H > min(seen) & own$TIME_H < max(seen))] else numeric()
    cbind(as.data.frame(lapply(g$identity[keys], function(x) rep(as.character(x), length(at))), col.names = keys, check.names = FALSE, optional = TRUE), data.frame(TIME_H = as.numeric(at)))
  }))
  list(data = d, terminal = terminal, between = between, summary = overall, notes = notes,
    gaps = data.frame(ID = vapply(before$end_gaps, `[[`, "", "label"), BEFORE = vapply(before$end_gaps, function(x) as.numeric(x$before), 0), AFTER = vapply(before$end_gaps, function(x) as.numeric(x$after), 0)),
    counts = data.frame(PROFILES = as.integer(before$profiles), IV_C0 = as.integer(before$iv_c0)))
}
# One SAS table as plain text and numbers. Dates and times become text; the page asks for elapsed hours.
web_sas <- function(path, kind) {
  if (kind == "xpt") {
    raw <- readBin(path, "raw", file.size(path)); raw[raw == as.raw(0L)] <- as.raw(32L)
    members <- length(gregexpr("HEADER RECORD[*]{7}MEMB(ER |V8 )", rawToChar(raw), useBytes = TRUE, perl = TRUE)[[1L]])
    pk_assert(members <= 1L, "このXPTファイルには表が2つ以上あります。表が1つのファイルにしてください。")
  }
  data <- if (kind == "xpt") haven::read_xpt(path, .name_repair = "minimal") else haven::read_sas(path, .name_repair = "minimal")
  labels <- vapply(data, function(x) { y <- attr(x, "label", exact = TRUE); if (is.null(y)) "" else as.character(y)[1L] }, "", USE.NAMES = FALSE)
  readable <- function(x) { bad <- !is.na(x) & !validUTF8(x); if (any(bad)) x[bad] <- iconv(x[bad], "CP932", "UTF-8", sub = "?"); x }
  plain <- lapply(data, function(x) {
    if (inherits(x, "POSIXct")) return(format(x, "%Y-%m-%dT%H:%M:%S", tz = "UTC"))
    if (inherits(x, "Date")) return(format(x, "%Y-%m-%d"))
    if (inherits(x, "difftime")) return(ifelse(is.na(x), NA_character_, format(as.POSIXct(as.numeric(x, units = "secs"), origin = "1970-01-01", tz = "UTC"), "%H:%M:%S")))
    if (is.numeric(x)) return(as.numeric(x))
    x <- readable(as.character(x)); x[!is.na(x) & trimws(x) == ""] <- NA_character_; x })
  list(data = as.data.frame(plain, check.names = FALSE, optional = TRUE, stringsAsFactors = FALSE), labels = readable(labels))
}
# rules: the conditions behind the values, repeated on every row so the file stands alone.
web_csv <- function(data, terminal, rules = list()) {
  keys <- setdiff(names(terminal), grep("^(LZ|C0)_", names(terminal), value = TRUE)); key <- function(d) do.call(paste, c(lapply(d[keys], as.character), sep = "\r"))
  extra <- terminal[match(key(data), key(terminal)), setdiff(names(terminal), c(keys, "LZ_ISSUE")), drop = FALSE]
  extra[!data$PARAMCD %in% c("LAMZ", "LAMZHL", "AUCIFO", "AUCPEO", "AUCPBEO", "CLFO", "VZFO", "CLO", "VZO"), grep("^LZ_", names(extra))] <- NA
  extra[data$PARAMCD %in% c("CMAX", "TMAX", "LAMZ", "LAMZHL"), grep("^C0_", names(extra))] <- NA
  data <- cbind(data, extra); for (name in names(rules)) data[[name]] <- rules[[name]]
  path <- tempfile(); on.exit(unlink(path)); pk_write_csv(data, path); paste(readLines(path, encoding = "UTF-8"), collapse = "\n") }
