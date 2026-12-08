# Monthly SAC-SMA soil-moisture accounting engine used by WaSSI().
#
# Independent R implementation of the Sacramento Soil Moisture Accounting model
# (Burnash et al. 1973; Burnash 1995), following the operation order of the GPL
# hydromad routine fland1 bundled in src/fland1.c. The rWaSSI monthly behaviour
# it reproduces is documented in CLEANROOM.md:
#   - storages start full; ADIMP, RIVA, SIDE and RSERV are 0, so the additional
#     impervious store and riparian/deep-recharge losses play no part;
#   - free-water depletion uses linear increments, fraction k * dinc, with
#     30 + 0.2 * (uzfwc + twx) / 30 increments per step; monthly steps multiply
#     UZK, LZSK and LZPK by 30;
#   - when ET empties the upper tension store, no upper free-to-tension transfer
#     is made in that step; stores below 1e-5 mm are discarded;
#   - lower tension water takes primary free-water overflow up to capacity.
#     Any remainder returns to upper free water;
#   - DailyStep = TRUE with monthly input runs 30 sub-steps of prcp/30 and
#     pet/30 without resetting the monthly runoff accumulators.
# Several expressions keep a specific evaluation order so that results match
# the earlier engine bit-for-bit where its branches are numerically sensitive.
#
# pet, prcp: forcing per step (mm). par: named UZTWM, UZFWM, UZK, ZPERC, REXP,
# LZTWM, LZFSM, LZFPM, LZSK, LZPK, PFREE (rates per day) and pctim (fraction).
# ini.states is accepted for compatibility but not used.
# Returns one row per step: fluxes in mm per step, storages (mm) at its end.
sacSma <- function(pet, prcp, par, inputScale = "monthly", DailyStep = FALSE,
                   ini.states = c(0, 0, 500, 500, 500, 0)) {
  p <- as.list(par)
  uztwm <- p$UZTWM; uzfwm <- p$UZFWM; lztwm <- p$LZTWM
  lzfsm <- p$LZFSM; lzfpm <- p$LZFPM
  zperc <- max(p$ZPERC, 0); rexp <- p$REXP; pfree <- p$PFREE; pctim <- p$pctim
  monthly <- inputScale == "monthly"
  nsub <- if (monthly && DailyStep) 30L else 1L
  rate <- if (monthly && !DailyStep) 30 else 1
  uzk <- p$UZK * rate; lzsk <- p$LZSK * rate; lzpk <- p$LZPK * rate
  parea <- 1 - pctim                 # pervious fraction (ADIMP = 0)
  lzm <- lztwm + lzfpm + lzfsm       # lower-zone capacity (RSERV = 0)
  hpl <- lzfpm / (lzfpm + lzfsm)     # primary share of lower free water

  uztwc <- uztwm; uzfwc <- uzfwm; lztwc <- lztwm; lzfsc <- lzfsm; lzfpc <- lzfpm
  n <- length(prcp)
  if (!n) stop("sacSma() needs at least one time step.")
  out <- matrix(0, n, 10L, dimnames = list(NULL, c("aetTot", "WaYldTot", "WYSurface",
    "WYInter", "WYBase", "uztwc", "uzfwc", "lztwc", "lzfpc", "lzfsc")))

  for (t in seq_len(n)) {
    px <- prcp[t] / nsub; edmnd <- pet[t] / nsub
    # rWaSSI quirk: runoff accumulators are reset per month, not per sub-step.
    aet <- 0; ssur <- 0; sif <- 0; sbf <- 0
    for (j in seq_len(nsub)) {
      # Evapotranspiration: upper tension, then upper free, then lower tension water.
      e1 <- edmnd * uztwc / uztwm
      red <- edmnd - e1
      uztwc <- uztwc - e1
      e2 <- 0
      if (uztwc <= 0) {
        e1 <- e1 + uztwc; uztwc <- 0; red <- edmnd - e1
        e2 <- min(uzfwc, red); uzfwc <- uzfwc - e2; red <- red - e2
      } else if (uztwc / uztwm < uzfwc / uzfwm) {
        # Upper free water is relatively fuller: equalise the two ratios.
        uzrat <- (uztwc + uzfwc) / (uztwm + uzfwm)
        uztwc <- uztwm * uzrat; uzfwc <- uzfwm * uzrat
      }
      e3 <- red * lztwc / (uztwm + lztwm)
      lztwc <- lztwc - e3
      if (lztwc < 0) { e3 <- e3 + lztwc; lztwc <- 0 }
      # Resupply lower tension water from lower free water (supplementary first).
      ratlz <- (lztwc + lzfpc + lzfsc) / lzm
      if (lztwc / lztwm < ratlz) {
        del <- (ratlz - lztwc / lztwm) * lztwm
        lztwc <- lztwc + del; lzfsc <- lzfsc - del
        if (lzfsc < 0) { lzfpc <- lzfpc + lzfsc; lzfsc <- 0 }
      }

      # rWaSSI quirk: tension and upper free water below 1e-5 mm are discarded.
      if (abs(uztwc) < 1e-5) uztwc <- 0
      if (abs(uzfwc) < 1e-5) uzfwc <- 0
      if (abs(lztwc) < 1e-5) lztwc <- 0

      # Rain fills upper tension water; the excess twx enters the free-water loop.
      twx <- px + uztwc - uztwm
      if (twx < 0) { uztwc <- uztwc + px; twx <- 0 } else uztwc <- uztwm
      roimp <- px * pctim

      ninc <- as.integer(30 + 0.2 * (uzfwc + twx) / 30)
      dinc <- 1 / ninc
      pinc <- twx / ninc
      duz <- uzk * dinc; dlzp <- lzpk * dinc; dlzs <- lzsk * dinc
      for (i in seq_len(ninc)) {
        # Baseflow from primary and supplementary free water.
        bf <- lzfpc * dlzp; lzfpc <- lzfpc - bf
        if (lzfpc <= 1e-4) { bf <- bf + lzfpc; lzfpc <- 0 }
        sbf <- sbf + bf
        bf <- lzfsc * dlzs; lzfsc <- lzfsc - bf
        if (lzfsc <= 1e-4) { bf <- bf + lzfsc; lzfsc <- 0 }
        sbf <- sbf + bf
        if (pinc + uzfwc <= 0.01) { uzfwc <- uzfwc + pinc; next }

        # Percolation demand grows with the lower-zone deficiency.
        defr <- 1 - (lztwc + lzfpc + lzfsc) / lzm
        perc <- (lzfpm * dlzp + lzfsm * dlzs) * uzfwc / uzfwm * (1 + zperc * defr^rexp)
        perc <- min(perc, uzfwc)
        uzfwc <- uzfwc - perc
        check <- lztwc + lzfpc + lzfsc + perc - lzm
        if (check > 0) { perc <- perc - check; uzfwc <- uzfwc + check }

        # Interflow, before this increment's water is added.
        del <- uzfwc * duz; sif <- sif + del; uzfwc <- uzfwc - del

        # Percolate to lower tension water (except PFREE), then to free water.
        perct <- perc * (1 - pfree)
        if (perct + lztwc <= lztwm) { lztwc <- lztwc + perct; percf <- 0 }
        else { percf <- perct + lztwc - lztwm; lztwc <- lztwm }
        percf <- percf + perc * pfree
        if (percf != 0) {
          ratlp <- lzfpc / lzfpm; ratls <- lzfsc / lzfsm
          # Denominator form matters bit-for-bit when LZFSM is tiny. When both
          # free stores are full the ratio is 0/0: route the water to primary,
          # whose overflow then fills lower tension water.
          fracp <- if (2 - ratlp - ratls > 0) min(1, hpl * 2 * (1 - ratlp) / (2 - ratlp - ratls)) else 1
          percs <- percf - percf * fracp
          lzfsc <- lzfsc + percs
          if (lzfsc > lzfsm) { percs <- percs - lzfsc + lzfsm; lzfsc <- lzfsm }
          lzfpc <- lzfpc + percf - percs
          # Fill lower tension storage first and return only the remainder.
          if (lzfpc > lzfpm) {
            lztwc <- lztwc + (lzfpc - lzfpm)
            lzfpc <- lzfpm
            if (lztwc > lztwm) {
              uzfwc <- uzfwc + (lztwc - lztwm)
              lztwc <- lztwm
            }
          }
        }

        # Increment water goes to upper free water; overflow is surface runoff.
        if (pinc != 0) {
          if (pinc + uzfwc <= uzfwm) uzfwc <- uzfwc + pinc
          else { ssur <- ssur + (pinc + uzfwc - uzfwm) * parea; uzfwc <- uzfwm }
        }
      }
      aet <- aet + (e1 + e2 + e3) * parea
      # With DailyStep, earlier sub-steps' interflow is rescaled by parea again.
      sif <- sif * parea
    }
    # Only the last sub-step's impervious runoff enters the yield. Yield is
    # floored at 0 and baseflow capped by it (both inactive unless prcp < 0).
    base <- sbf * parea
    yield <- max(0, roimp + ssur + sif + base)
    out[t, ] <- c(aet, yield, ssur, sif, min(base, yield),
                  uztwc, uzfwc, lztwc, lzfpc, lzfsc)
  }
  as.data.frame(out)
}
