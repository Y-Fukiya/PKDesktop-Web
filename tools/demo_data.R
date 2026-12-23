# Artificial data for the public demo. No value comes from a person or a study.
demo_tables <- function() {
  frame <- function(n, prefix, dose, times, curve, unit = "ng/mL") {
    # Fixed multipliers stand in for between-subject variation, so every build is identical.
    cl <- exp(.28 * sin(seq_len(n) * 2.1)); v <- exp(.18 * cos(seq_len(n) * 1.3)); ka <- exp(.35 * sin(seq_len(n) * .7 + 1))
    do.call(rbind, lapply(seq_len(n), function(i) {
      noise <- 1 + .05 * sin(i * 3.7 + seq_along(times) * 1.9)
      data.frame(STUDYID = "DEMO", ID = sprintf("%s-%02d", prefix, i), SEX = if (i %% 2) "M" else "F", AGE = 24 + (i * 7) %% 31,
        WEIGHT = round(52 + (i * 11) %% 34 + .4 * i, 1), PERIOD = "1", ANALYTE = "parent", DOSE_MG = dose, TIME_H = times,
        CONC = signif(curve(times, cl[i], v[i], ka[i]) * noise, 4), UNIT = unit, BLQ = "N", stringsAsFactors = FALSE)
    }))
  }
  late <- 2 / 60 # Samples after dosing are drawn two minutes late, as in real schedules.
  nominal <- c(0, .5, 1, 2, 3, 4, 6, 8, 12, 24, 36, 48)
  oral_curve <- function(dose) function(t, cl, v, ka) {
    k <- 6 * cl / (60 * v); a <- 1.1 * ka; dose * 1000 / (60 * v) * a / (a - k) * (exp(-k * t) - exp(-a * t)) }
  times <- ifelse(nominal > 0, round(nominal + late, 4), 0)
  oral <- frame(12L, "PO", 100, times, oral_curve(100))
  oral$CONC[oral$TIME_H == 0] <- 0
  oral$DOSE_UNIT <- "mg"; oral$ROUTE <- "ORAL"
  low <- frame(8L, "LD", 5, times, oral_curve(5))
  blank <- low$CONC < 2 | low$ID == "LD-08"        # LD-08 is below the limit throughout
  blank <- blank | (low$ID == "LD-03" & low$TIME_H == times[7]) # one BLQ between quantified samples
  low$BLQ[blank] <- "Y"; low$CONC[blank] <- NA; low$LLOQ <- 2
  low$DOSE_UNIT <- "mg"; low$ROUTE <- "ORAL"
  low$CONC[low$ID == "LD-05" & low$TIME_H == times[5]] <- NA    # result missing
  low$TIME_H[low$ID == "LD-06" & low$TIME_H == times[4]] <- NA  # time missing
  iv_times <- round(c(5 / 60, .25, .5, 1, 2, 4, 8, 12, 24), 4)
  iv <- frame(6L, "IV", 50, iv_times, function(t, cl, v, ka) 50 * 1000 / (20 * v) * (.7 * exp(-1.6 * ka * t) + .3 * exp(-.12 * cl / v * t)))
  iv$DOSE_UNIT <- "mg"; iv$ROUTE <- "INTRAVENOUS BOLUS"
  # Day 7 of 100 mg every 12 h: the sum of all earlier doses. The last trough is drawn 3 minutes before the next dose.
  steady <- frame(10L, "SS", 100, c(0, times[2:9][times[2:9] < 11], 11.95), function(t, cl, v, ka) {
    k <- 6 * cl / (60 * v); a <- 1.1 * ka; 100 * 1000 / (60 * v) * a / (a - k) * (exp(-k * t) / (1 - exp(-k * 12)) - exp(-a * t) / (1 - exp(-a * 12))) })
  steady$DAY <- 7; steady$DOSE_UNIT <- "mg"; steady$ROUTE <- "ORAL"
  missed <- steady$ID == "SS-07" & steady$TIME_H == 0; steady$CONC[missed] <- signif(steady$CONC[missed] * .55, 4) # as after a missed dose
  list(oral = oral, steady = steady, lowdose = low, iv = iv)
}
