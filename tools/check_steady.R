# Usage: Rscript tools/check_steady.R
# Steady-state values against hand-written formulas and PKNCA's own functions. Synthetic data only.
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))); source(file.path(here, "demo_data.R")); setwd(file.path(here, "..", "site"))
api <- new.env(); sys.source("nca_core.R", api); sys.source("web_api.R", api); near <- function(a, b, tol = 1e-12) stopifnot(length(a) == length(b), all(abs(a - b) <= tol * abs(b)))
spec <- function(...) modifyList(list(id = "ID", time = "TIME_H", concentration = "CONC", unit_column = "UNIT", blq_column = "BLQ", blq = "exclude", c0_method = "none", terminal_method = "none", dosing_context = "ongoing", auc_method = "lin up/log down"), list(...))
run <- function(d, tau, at = 0, tol = .25, predose = "none", clearance = NULL, ...) api$web_nca(d, spec(...), NULL, list(tau = tau, at = at, tolerance = tol, predose = predose, dose_column = "DOSE"), clearance)
get <- function(r, code, id = r$data$ID[1]) r$data$AVAL[r$data$PARAMCD == code & r$data$ID == id]
area <- function(t, y, log_down = TRUE) { h <- diff(t); a <- head(y, -1); b <- tail(y, -1); sum(ifelse(log_down & b < a & b > 0, h * (a - b) / log(a / b), h * (a + b) / 2)) }
fails <- function(x, text) stopifnot(inherits(e <- tryCatch(x, error = identity), "error"), grepl(text, conditionMessage(e), fixed = TRUE))

# The demo data: the last trough at 11.95 h is held to 12 h.
d <- demo_tables()$steady; d$DOSE <- d$DOSE_MG
for (method in c("linear", "lin up/log down")) { r <- run(d, 12, auc_method = method)
  for (id in unique(d$ID)) { x <- d[d$ID == id, ]; a <- area(c(x$TIME_H, 12), c(x$CONC, tail(x$CONC, 1)), method != "linear")
    near(get(r, "AUCTAU", id), a); near(get(r, "CMIN", id), min(x$CONC)); near(get(r, "CMAX", id), max(x$CONC)); near(get(r, "CAVG", id), a / 12)
    near(get(r, "FLUCP", id), 100 * (max(x$CONC) - min(x$CONC)) / (a / 12)); near(get(r, "CLFTAU", id), 100 / (a / 1000))
    near(get(r, "FLUCP", id), PKNCA::pk.calc.deg.fluc(cmax = max(x$CONC), cmin = PKNCA::pk.calc.cmin(x$CONC), cav = PKNCA::pk.calc.cav(a, 0, 12))) } }
stopifnot(identical(r$notes$ID, "SS-07"), grepl("定常状態に達しているか", r$notes$TEXT), all(r$data$N_INPUT == 9L))

# At steady state AUCtau equals the single-dose AUCinf, so CL and Cavg return the true values.
fine <- c(0, exp(seq(log(.001), log(8), length.out = 400))); k <- .15; v <- 20
bolus <- data.frame(ID = "A", TIME_H = c(0, fine[-1]), CONC = 100 / v * exp(-k * c(8, fine[-1])) / (1 - exp(-k * 8)), UNIT = "mg/L", BLQ = "N", DOSE = 100, DOSE_UNIT = "mg", ROUTE = "INTRAVENOUS BOLUS")
r <- run(bolus, 8, c0_method = "backextrap"); near(get(r, "CLTAU"), k * v, 1e-10); near(get(r, "CAVG"), 100 / (k * v) / 8, 1e-10); near(get(r, "C0"), 100 / v / (1 - exp(-k * 8)), 1e-10); near(get(r, "CMIN"), min(bolus$CONC))
stopifnot(is.na(get(run(bolus, 8), "AUCTAU"))) # the trough is never taken as the starting value of a bolus
peak <- bolus; peak$CONC[1] <- 100 / v / (1 - exp(-k * 8)); near(get(run(peak, 8), "CLTAU"), k * v, 1e-10) # a sample at the dose that is the peak is

# The same interval timed from the first dose, among other samples, gives the same answer.
x <- d[d$ID == "SS-01", ]; one <- run(x, 12); moved <- x; moved$TIME_H <- moved$TIME_H + 144; moved$TIME_H[1] <- 143.9
extra <- moved[c(1, 1, 1), ]; extra$TIME_H <- c(24, 132, 157); extra$CONC <- c(5000, 1, 9000); r <- run(rbind(extra, moved), 12, 144)
near(r$data$AVAL, one$data$AVAL, 1e-10); stopifnot(any(grepl("少し前の採血", r$notes$TEXT)))
# A sample just after tau is used by interpolation; one beyond the window never is.
late <- x; late$TIME_H[nrow(late)] <- 12.1; y <- tail(late$CONC, 2); t <- tail(late$TIME_H, 2); at <- y[1] * (y[2] / y[1])^((12 - t[1]) / (t[2] - t[1])); near(get(run(late, 12), "AUCTAU"), area(c(head(late$TIME_H, -1), 12), c(head(late$CONC, -1), at)))
late$TIME_H[nrow(late)] <- 14; stopifnot(is.na(get(run(late, 12), "AUCTAU")), is.na(get(run(late, 12), "CLFTAU")))

# A rise just after tau means the next dose came first: that sample is not used at all.
next_dose <- rbind(x, transform(x[nrow(x), ], TIME_H = 12.1, CONC = 5000)); r <- run(next_dose, 12); near(r$data$AVAL, one$data$AVAL); stopifnot(any(grepl("次の投与の後", r$notes$TEXT)))
r <- run(next_dose[-nrow(x), ], 12); stopifnot(is.na(get(r, "AUCTAU"))); near(get(r, "CMAX"), get(one, "CMAX"))

# Values that cannot be known stay empty, with the reason.
low <- x; low$BLQ[nrow(low)] <- "Y"; low$CONC[nrow(low)] <- NA; r <- run(low, 12); stopifnot(is.na(get(r, "CMIN")), is.na(get(r, "FLUCP")), is.na(get(r, "AUCTAU")), any(grepl("BLQがあるため", r$notes$TEXT)))
r <- run(low, 12, blq = "zero"); near(get(r, "CMAX"), max(x$CONC)); stopifnot(get(r, "CMIN") == 0)
bare <- x[-c(1, nrow(x)), ]; r <- run(bare, 12); stopifnot(is.na(get(r, "CMIN")), is.na(get(r, "AUCTAU")), any(grepl("採血がないため", r$notes$TEXT)))
odd <- x; odd$DOSE[3] <- 50; r <- run(odd, 12); stopifnot(is.na(get(r, "CLFTAU")), !is.na(get(r, "AUCTAU"))); odd <- x; odd$DOSE_UNIT <- "mg/kg"; stopifnot(is.na(get(run(odd, 12), "CLFTAU")))
r <- run(x[setdiff(names(x), "ROUTE")], 12); stopifnot(!"CLFTAU" %in% r$data$PARAMCD)
blank <- x; blank$ID <- "Z"; blank$BLQ <- "Y"; blank$CONC <- NA; r <- run(rbind(x, blank), 12); stopifnot(is.na(get(r, "AUCTAU", "Z")), is.na(get(r, "CMAX", "Z"))); near(get(r, "AUCTAU", "SS-01"), get(one, "AUCTAU"))
gone <- x; gone$ID <- "G"; gone$TIME_H <- gone$TIME_H + 100; r <- run(rbind(x, gone), 12); stopifnot(!"G" %in% r$data$ID, any(r$notes$ID == "G"))
two <- rbind(transform(x, PERIOD = "1"), transform(x, PERIOD = "2", CONC = CONC * 2, DOSE = 200)); r <- run(two, 12, groups = list("PERIOD")); near(r$data$AVAL[r$data$PARAMCD == "CLFTAU"], rep(get(one, "CLFTAU"), 2)); near(r$data$AVAL[r$data$PARAMCD == "AUCTAU"], get(one, "AUCTAU") * 1:2)
# Entries that span another dose are pointed out; ordinary profiles are not.
twice <- rbind(x[-nrow(x), ], transform(x, TIME_H = TIME_H + 12)); said <- function(r, text) any(grepl(text, r$notes$TEXT, fixed = TRUE))
stopifnot(said(run(twice, 24), "再び上がっています"), said(run(twice, 12, 6, 1.2), "再び上がっています"), !said(run(twice, 12), "再び上がっています"), !said(run(d, 12), "再び上がっています"), !said(run(bolus, 8, c0_method = "backextrap"), "再び上がっています"))
# A missing trough may be replaced by the one at the end, only when asked.
bare <- x[-1, ]; stopifnot(is.na(get(run(bare, 12), "AUCTAU"))); r <- run(bare, 12, predose = "end"); near(get(r, "AUCTAU"), area(c(0, bare$TIME_H, 12), c(tail(bare$CONC, 1), bare$CONC, tail(bare$CONC, 1)))); near(get(r, "CMIN"), min(bare$CONC)); stopifnot(said(r, "代用しました"), all(r$data$N_INPUT == nrow(bare)))
stopifnot(identical(run(x, 12, predose = "end")$data, one$data), is.na(get(run(bare[-nrow(bare), ], 12, predose = "end"), "AUCTAU")))
# A sample just outside the window comes with the width that would include it, and that width works.
late <- x; late$TIME_H[nrow(late)] <- 12.35; r <- run(late, 12); stopifnot(said(r, "0.35 h以上"), !any(grepl("AUCLST", r$notes$TEXT)), is.na(get(r, "AUCTAU")), !is.na(get(run(late, 12, tol = .35), "AUCTAU")))
early <- x; early$TIME_H[1] <- -.5; stopifnot(said(run(early, 12), "0.5 h以上"), !is.na(get(run(early, 12, tol = .5), "AUCTAU")))
# Clearance only for the compound that was given.
two <- rbind(transform(x, ANALYTE = "P"), transform(x, ANALYTE = "M", CONC = CONC * .3)); r <- run(two, 12, groups = list("ANALYTE"), clearance = "P"); stopifnot(identical(r$data$ANALYTE[r$data$PARAMCD == "CLFTAU"], "P"), sum(r$data$PARAMCD == "AUCTAU") == 2L); near(get(r, "CLFTAU"), get(one, "CLFTAU"))
fails(run(x, 0), "投与間隔"); fails(run(x, 12, 500), "濃度がありません"); fails(run(x, 12, tol = 2), "10%"); fails(run(x, 12, c0_method = "zero"), "0にできません")
cat("steady state: all checks passed\n")
