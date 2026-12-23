# Joins the unchanged local calculation to the page. Also used to build the reference answers.
web_nca <- function(data, specification) {
  s <- desktop_nca_specification(data, specification)
  before <- desktop_nca_preflight(data, s)
  value <- pkapp_nca(data, specification)
  d <- value$data
  overall <- do.call(rbind, lapply(unique(d$PARAMCD), function(code) {
    rows <- d[d$PARAMCD == code, , drop = FALSE]
    summary <- desktop_explore_summary(rows, id = s$id, overall = TRUE)[1L, ]
    cbind(data.frame(PARAMCD = code, UNIT = rows$AVALU[1L]), summary[c("N", "平均", "SD", "算術CV%", "幾何平均", "幾何CV%", "中央値", "最小", "最大")])
  }))
  # The local app's own wording; the leading "ID=... / ..." becomes its own column.
  text <- unique(as.character(desktop_nca_public_warnings(value)))
  own <- startsWith(text, paste0(s$id, "="))
  notes <- data.frame(ID = ifelse(own, sub("^[^=]+=(.*?)( / |：).*$", "\\1", text, perl = TRUE), ""), TEXT = ifelse(own, sub("^.*?：", "", text, perl = TRUE), text))
  text_or <- function(x) if (length(x)) paste(vapply(unlist(x), desktop_nca_diagnostic_label, ""), collapse = "、") else ""
  keys <- c(s$id, unlist(s$groups))
  terminal <- do.call(rbind, lapply(value$trace$groups, function(g) {
    fit <- g$terminal$selected; x <- fit$diagnostics; number <- function(v) if (is.null(v)) NA_real_ else as.numeric(v)
    cbind(as.data.frame(lapply(g$identity[keys], as.character), col.names = keys, check.names = FALSE, optional = TRUE),
      data.frame(LZ_N = number(fit$n_points), LZ_START_H = number(fit$start_h), LZ_END_H = number(fit$end_h), LZ_R2 = number(x$r.squared), LZ_ADJ_R2 = number(x$adj.r.squared),
        LZ_SPAN = number(x$span.ratio), LZ_LOG_INTERCEPT = number(x$intercept), LZ_SLOPE = number(x$slope), LZ_ISSUE = text_or(unique(c(g$terminal$reason, g$terminal$quality_reasons)))))
  }))
  # BLQ samples with quantified samples on both sides matter most when BLQ counts as zero.
  audit <- value$trace$rows
  between <- do.call(rbind, lapply(value$trace$groups, function(g) {
    own <- audit[audit$PROFILE == g$profile & !audit$IMPUTED, , drop = FALSE]; seen <- own$TIME_H[which(own$QUANTIFIABLE & !own$BLQ)]
    at <- if (length(seen)) own$TIME_H[which(own$BLQ & own$TIME_H > min(seen) & own$TIME_H < max(seen))] else numeric()
    data.frame(ID = rep(as.character(g$identity[[s$id]]), length(at)), TIME_H = as.numeric(at))
  }))
  list(data = d, terminal = terminal, between = between, summary = overall, notes = notes,
    gaps = data.frame(ID = vapply(before$end_gaps, `[[`, "", "label"), BEFORE = vapply(before$end_gaps, function(x) as.numeric(x$before), 0), AFTER = vapply(before$end_gaps, function(x) as.numeric(x$after), 0)),
    counts = data.frame(PROFILES = as.integer(before$profiles), IV_C0 = as.integer(before$iv_c0)))
}
web_csv <- function(data, terminal) {
  keys <- setdiff(names(terminal), grep("^LZ_", names(terminal), value = TRUE)); key <- function(d) do.call(paste, c(lapply(d[keys], as.character), sep = "\r"))
  extra <- terminal[match(key(data), key(terminal)), setdiff(names(terminal), c(keys, "LZ_ISSUE")), drop = FALSE]
  extra[!data$PARAMCD %in% c("LAMZ", "LAMZHL", "AUCIFO", "AUCPEO", "CLFO", "VZFO"), ] <- NA
  data <- cbind(data, extra); path <- tempfile(); on.exit(unlink(path)); pk_write_csv(data, path); paste(readLines(path, encoding = "UTF-8"), collapse = "\n") }
