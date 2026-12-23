# Joins the unchanged local calculation to the page. Also used to build the reference answers.
# auc_to adds the AUC from 0 to that time while every other value still uses all samples.
web_nca <- function(data, specification, auc_to = NULL, steady = NULL, clearance = NULL) {
  if (!is.null(steady)) { ready <- web_steady_input(data, specification, steady); data <- ready$data; specification <- ready$specification }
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
  if (!is.null(steady)) { d <- web_steady_values(d, ready); 
    lines <- lines[!grepl("：AUCLST：", lines, fixed = TRUE)]; lines <- gsub("AUCLST・|・AUCLST", "", gsub("AUCINT", "AUCTAU", lines, fixed = TRUE)) # not shown for an interval
    lines <- c(lines, ready$notes) }
  # The dose belongs to one compound, so a metabolite gets no clearance from it.
  if (!is.null(clearance)) { d <- d[!(d$PARAMCD %in% c("CLFO", "VZFO", "CLO", "VZO", "CLFTAU", "CLTAU") & as.character(d$ANALYTE) != clearance), , drop = FALSE]; rownames(d) <- NULL }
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
# ---- Repeated dosing at steady state: one dosing interval. The local app has no such analysis.
# The unchanged calculation gives Cmax, Tmax and the AUC to tau; the rest follows from those and the samples.
web_steady_input <- function(data, specification, steady) {
  tau <- as.numeric(steady$tau); at <- as.numeric(steady$at %||% 0); slack <- as.numeric(steady$tolerance %||% 0)
  pk_assert(length(tau) == 1L && is.finite(tau) && tau > 0, "投与間隔は正の時間（h）にしてください。")
  pk_assert(length(at) == 1L && is.finite(at) && at >= 0, "解析する投与の時刻は0以上の時間（h）にしてください。")
  pk_assert(length(slack) == 1L && is.finite(slack) && slack >= 0 && slack <= tau / 10, "採血時刻の許容幅は、投与間隔の10%以下にしてください。")
  pk_assert(!identical(specification$c0_method, "zero"), "定常状態では、投与時の濃度を0にできません。")
  fill <- identical(steady$predose, "end")
  id <- specification$id; keys <- c(id, unlist(specification$groups)); time <- specification$time; conc <- specification$concentration
  group <- desktop_pk_group(data, keys); data[[time]] <- as.numeric(data[[time]]); if (at != 0) data[[time]] <- round(data[[time]] - at, 9) # 144.1 - 144 is not exactly 0.1
  blq <- if (nzchar(specification$blq_column %||% "")) desktop_pk_flag(data[[specification$blq_column]], specification$blq_column, "strict") else rep(FALSE, nrow(data))
  # Minutes turned into hours can miss the dose or tau by a rounding error, which would leave two samples at one time.
  for (exact in c(0, tau)) data[[time]][which(abs(data[[time]] - exact) < 1e-6)] <- exact
  notes <- character(); profiles <- list(); kept <- list()
  for (g in unique(group$group)) {
    rows <- which(group$group == g); name <- paste(paste(keys, unlist(group$identities[rows[1L], ]), sep = "="), collapse = " / ")
    note <- function(...) notes <<- c(notes, paste0(name, "：", ...))
    own <- data[rows[is.na(data[[time]][rows]) | (data[[time]][rows] >= -slack - 1e-9 & data[[time]][rows] <= tau + slack + 1e-9)], , drop = FALSE]
    low <- blq[match(rownames(own), rownames(data))]; t <- own[[time]]; y <- as.numeric(own[[conc]]); seen <- !is.na(t) & (low | !is.na(y))
    if (!any(seen)) { note("指定した投与間隔に濃度がないため、計算していません"); next }
    # A concentration that rises just after tau shows that the next dose had already been given.
    inside <- which(seen & !low & t >= 0 & t <= tau); before <- if (length(inside)) y[inside[which.max(t[inside])]] else NA_real_; after <- which(seen & !low & t > tau); after <- after[order(t[after])]
    risen <- after[which(diff(c(before, y[after])) > 0)]
    if (length(risen)) { note("投与間隔の終わりより後の採血で濃度が上がっているため、次の投与の後とみて使っていません"); keep <- is.na(t) | t < min(t[risen]); own <- own[keep, , drop = FALSE]; t <- t[keep]; y <- y[keep]; low <- low[keep]; seen <- seen[keep] }
    # A trough drawn shortly before the dose stands for the concentration at the dose.
    early <- which(seen & t < 0)
    if (length(early) && !any(seen & t == 0)) { use <- early[which.max(t[early])]; note("投与の少し前の採血を、投与直前の濃度として使いました"); t[use] <- 0 }
    keep <- is.na(t) | t >= 0; own <- own[keep, , drop = FALSE]; t <- t[keep]; y <- y[keep]; low <- low[keep]; seen <- seen[keep]; own[[time]] <- t
    zero <- identical(specification$blq, "zero"); level <- ifelse(low, if (zero) 0 else NA_real_, y); quantified <- seen & !low & y > 0
    start <- which(seen & t == 0); end <- which(seen & t >= tau - slack - 1e-9); end <- if (length(end)) end[which.min(abs(t[end] - tau))] else integer()
    # Say how much wider the window must be when a sample was only just missed.
    wide <- data[rows, , drop = FALSE]; far <- wide[[time]]; far_y <- as.numeric(wide[[conc]]); ok <- !is.na(far) & (!is.na(far_y) | blq[rows])
    widen <- function(where, gap) { gap <- gap[gap <= tau / 10]; if (length(gap)) { need <- ceiling(round(min(gap) * 100, 6)) / 100; if (need <= tau / 10) note(where, "の採血が許容幅の外にあります。使うには、許容幅を", format(need), " h以上にしてください") } }
    if (!length(start)) widen("投与直前", -far[ok & far < -slack])
    if (!length(end)) { top <- if (any(seen & !low)) y[seen & !low][which.max(t[seen & !low])] else Inf; widen("投与間隔の終わり", c(tau - far[ok & far < tau - slack], (far - tau)[ok & far > tau + slack & (is.na(far_y) | far_y <= top)])) }
    # A fall and a second rise within the interval suggest that it spans another dose.
    use <- which(quantified & t <= tau); use <- use[order(t[use])]; v <- y[use]
    if (length(v) > 2L && any(cummax(v) >= 1.5 * v & rev(cummax(rev(v))) >= 1.5 * v)) note("投与間隔の途中で、濃度が下がってから再び上がっています。別の投与が含まれていないか、投与間隔と、解析する投与の時刻を確認してください")
    route <- if ("ROUTE" %in% names(own)) unique(as.character(own$ROUTE)) else NA_character_
    cmin <- if (any(seen & low) && !zero) list(NA_real_, "投与間隔の中にBLQがあるため、Cminを決められません") else
      if (!length(start) && !length(end)) list(NA_real_, "投与直前にも投与間隔の終わりにも採血がないため、Cminを決められません") else list(min(level[seen]), "")
    if (length(start) == 1L && length(end) == 1L && start != end && quantified[start] && quantified[end]) {
      change <- 100 * (y[end] / y[start] - 1)
      if (abs(change) > 20) note("投与間隔の終わりの濃度が投与直前より", formatC(abs(change), format = "f", digits = 0), "%", if (change > 0) "高く" else "低く", "なっています。定常状態に達しているか確認してください")
    }
    # After a bolus the concentration jumps at the dose, so the trough is not the starting value.
    if (identical(route, "INTRAVENOUS BOLUS") && length(start) == 1L) { after <- which(seen & t > 0); after <- after[which.min(t[after])]
      if (length(after) && (low[start] || (!is.na(level[after]) && y[start] < y[after]))) { own <- own[-start, , drop = FALSE]; t <- t[-start]; quantified <- quantified[-start]; seen <- seen[-start] } }
    # The last trough is usually drawn just before the next dose; its value is held to tau.
    last <- if (any(quantified)) max(t[quantified]) else NA_real_
    held <- is.finite(last) && last < tau && last >= tau - slack - 1e-9 && !any(seen & t > last)
    if (held) { add <- own[which(quantified & t == last)[1L], , drop = FALSE]; add[[time]] <- tau; own <- rbind(own, add) }
    filled <- fill && !length(start) && !identical(route, "INTRAVENOUS BOLUS") && length(end) == 1L && quantified[end]
    if (filled) { add <- own[end, , drop = FALSE]; add[[time]] <- 0; own <- rbind(add, own); note("投与直前の採血がないため、投与間隔の終わりの濃度で代用しました") }
    dose <- web_steady_dose(own, steady$dose_column, route)
    for (text in c(cmin[[2L]], dose$reason)) if (nzchar(text)) note(text)
    kept[[length(kept) + 1L]] <- own; profiles[[length(profiles) + 1L]] <- list(key = unlist(group$identities[rows[1L], ], use.names = FALSE), cmin = cmin, dose = dose, added = held + filled)
  }
  pk_assert(length(kept) > 0L, "指定した投与間隔に濃度がありません。投与間隔と、解析する投与の時刻を確認してください。")
  data <- do.call(rbind, kept); rownames(data) <- NULL
  specification[c("dose", "derived_parameters")] <- NULL
  specification$terminal_method <- "none"; specification$dosing_context <- "ongoing"; specification$start <- 0; specification$end <- tau
  specification$include_aucint <- TRUE; if (slack > 0) specification$end_tolerance_h <- slack
  list(data = data, specification = specification, notes = notes, profiles = profiles, keys = keys, tau = tau)
}
web_steady_dose <- function(own, column, route) {
  if (is.null(column) || !all(c(column, "DOSE_UNIT") %in% names(own)) || length(route) != 1L || is.na(route)) return(NULL)
  code <- if (route %in% c("ORAL", "EXTRAVASCULAR")) "CLFTAU" else if (startsWith(route, "INTRAVENOUS")) "CLTAU" else return(NULL)
  amount <- unique(own[[column]]); unit <- unique(as.character(own$DOSE_UNIT)); size <- if (length(unit) == 1L && !is.na(unit)) desktop_nca_unit(unit, "mass")
  if (length(amount) != 1L || is.na(amount) || amount <= 0 || is.null(size)) return(list(code = code, mg = NA_real_, reason = "投与量か単位が1つに決まらないため、クリアランスを計算できません"))
  list(code = code, mg = as.numeric(amount) * size$factor, reason = "")
}
web_steady_values <- function(d, ready) {
  key <- function(x) do.call(paste, c(lapply(x, as.character), sep = "\r")); own <- key(d[ready$keys]); out <- list()
  codes <- unique(unlist(lapply(ready$profiles, function(p) p$dose$code)))
  for (p in ready$profiles) {
    rows <- d[own == paste(p$key, collapse = "\r"), , drop = FALSE]; get <- function(code) rows$AVAL[rows$PARAMCD == code]; why <- function(code) { x <- rows$NCA_EXCLUDE[rows$PARAMCD == code]; if (is.na(x)) "" else x }
    area <- get("AUCINT"); top <- get("CMAX"); unit <- rows$AVALU[rows$PARAMCD == "CMAX"]; no_area <- why("AUCINT")
    cmin <- if (is.na(top)) list(NA_real_, why("CMAX")) else p$cmin
    rows$N_INPUT <- rows$N_INPUT - as.integer(p$added) # held or substituted values are not samples
    rows <- rows[rows$PARAMCD != "AUCLST", , drop = FALSE]; auc <- rows$PARAMCD == "AUCINT"; rows$PARAMCD[auc] <- "AUCTAU"; rows$PARAM[auc] <- "AUC Over Dosing Interval"
    add <- function(code, label, value, unit, reason) { x <- rows[1L, , drop = FALSE]; x$PARAMCD <- code; x$PARAM <- label; x$AVAL <- value; x$AVALU <- unit
      x$PARAM_STATUS <- if (is.na(value)) "not_calculable" else "calculated"; x$NCA_EXCLUDE <- if (is.na(value)) reason else NA_character_; if ("POLICY_ASSIGNED" %in% names(x)) x$POLICY_ASSIGNED <- FALSE; x }
    mean <- area / ready$tau; positive <- !is.na(mean) && mean > 0
    extra <- list(add("CMIN", "Min Conc", cmin[[1L]], unit, cmin[[2L]]), add("CAVG", "Average Concentration", mean, unit, no_area),
      add("FLUCP", "Fluctuation%", if (positive) 100 * (top - cmin[[1L]]) / mean else NA_real_, "%", if (nzchar(no_area)) no_area else cmin[[2L]]))
    for (code in codes) { factor <- desktop_nca_unit(unit, "concentration"); dose <- p$dose; ok <- identical(dose$code, code) && !is.na(dose$mg) && !is.null(factor) && positive
      extra[[length(extra) + 1L]] <- add(code, if (code == "CLTAU") "Total CL for Dose Interval" else "Apparent CL for Dose Interval", if (ok) dose$mg / (area * factor$factor) else NA_real_, "L/h",
        if (!identical(dose$code, code)) "投与経路が違うため計算しません" else if (nzchar(dose$reason)) dose$reason else if (is.null(factor)) "濃度の単位を換算できないため、クリアランスを計算できません" else no_area) }
    out[[length(out) + 1L]] <- do.call(rbind, c(list(rows), extra))
  }
  d <- do.call(rbind, out); rownames(d) <- NULL; d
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
