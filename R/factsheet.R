# names and topics match nfhs5_factsheet_indicators()
.nfhs3_fs_recode <- function(design, table, file, ...) {
  d <- .NFHS3_DESIGN[[design]]
  r <- c(
    table = table, w = d[["weight"]], ws = d[["sweight"]], st = d[["state"]],
    res = d[["res"]], file = file
  )
  o <- c(...)
  r[names(o)] <- o
  r
}

.NFHS3_FS_RECODES <- list(
  pr = .nfhs3_fs_recode("household", "household_member", "household members"),
  hr = .nfhs3_fs_recode("household", "household", "households"),
  ir = .nfhs3_fs_recode("individual", "individual", "women's interviews"),
  kr = .nfhs3_fs_recode("individual", "children", "births in the last 5 years"),
  dv = .nfhs3_fs_recode("individual", "individual", "women's interviews (domestic violence module)", w = "d005", ws = "d005"),
  mr = .nfhs3_fs_recode("men", "men", "men's interviews"),
  menb = .nfhs3_fs_recode("household", "men_measured", "men measured in the household, linked to their interview", w = "mv005", ws = "mv005s")
)

.fsi <- function(id, recode, value, pop = TRUE, type = "pct") {
  list(
    id = id, recode = recode, value = rlang::enexpr(value), pop = rlang::enexpr(pop),
    type = type
  )
}

.NFHS3_FS_SCALE <- c(ratio1000 = 1000, pct = 100, mean = 1)

.nfhs3_fs_num_den <- function(v, w, type) {
  den <- if (type == "ratio1000") rlang::expr(!!w * (1 - !!v)) else w
  list(
    num = rlang::expr(sum(ifelse(is.na(!!v) | is.na(!!w), 0, !!w * !!v), na.rm = TRUE)),
    den = rlang::expr(sum(ifelse(is.na(!!v) | is.na(!!w), 0, !!den), na.rm = TRUE))
  )
}

.nfhs3_fs_defs <- function() {
  vax <- function(x) rlang::expr(!is.na(!!rlang::sym(x)) & !!rlang::sym(x) %in% 1:3)
  c1223 <- quote(b5 == 1 & v008 - b3 >= 12 & v008 - b3 <= 23)
  dpt3 <- rlang::expr(!!vax("h3") & !!vax("h5") & !!vax("h7"))
  polio3 <- rlang::expr(!!vax("h4") & !!vax("h6") & !!vax("h8"))
  full <- rlang::expr(!!vax("h2") & !!vax("h9") & !!polio3 & !!dpt3)

  defs <- list(
    .fsi(1, "pr", hv106 %in% 1:3, hv103 == 1 & hv104 == 2 & hv105 >= 6 & hv105 < 98),
    .fsi(2, "pr", hv105 < 15, hv103 == 1),
    .fsi(3, "pr", hv104 == 2, hv103 == 1 & hv104 %in% 1:2, type = "ratio1000"),
    .fsi(7, "hr", hv206 == 1, !is.na(hv206) & hv206 %in% 0:1),
    .fsi(8, "hr", hv201 %in% c(11, 12, 13, 14, 21, 31, 41, 51, 72, 92), !is.na(hv201)),
    .fsi(9, "hr", hv205 %in% c(11, 12, 13, 15, 21, 22, 41) & !is.na(hv225) & hv225 == 0, !is.na(hv205)),
    .fsi(10, "hr", hv226 %in% 1:4, !is.na(hv226)),
    .fsi(12, "hr", sh64 == 1, !is.na(sh64)),
    .fsi(14, "ir", (!is.na(v106) & v106 >= 2) | (!is.na(v155) & v155 %in% 1:2)),
    .fsi(15, "mr", (!is.na(mv106) & mv106 >= 2) | (!is.na(mv155) & mv155 %in% 1:2), mv012 < 50),
    .fsi(16, "ir", !is.na(v133) & v133 >= 10 & v133 < 98, !is.na(v133) & v133 < 98),
    .fsi(17, "mr", !is.na(mv133) & mv133 >= 10 & mv133 < 98, mv012 < 50 & !is.na(mv133) & mv133 < 98),
    .fsi(20, "ir", !is.na(s310c) & s310c < 18, v012 >= 20 & v012 <= 24),
    .fsi(23, "ir", (!is.na(v201) & v201 > 0) | (!is.na(v213) & v213 == 1), v012 >= 15 & v012 <= 19),
    .fsi(28, "ir", v313 > 0, v502 == 1),
    .fsi(29, "ir", v313 == 3, v502 == 1),
    .fsi(30, "ir", v312 == 6, v502 == 1),
    .fsi(31, "ir", v312 == 7, v502 == 1),
    .fsi(32, "ir", v312 == 2, v502 == 1),
    .fsi(33, "ir", v312 == 1, v502 == 1),
    .fsi(34, "ir", v312 == 5, v502 == 1),
    .fsi(36, "ir", v626 %in% 1:2, v502 == 1),
    .fsi(37, "ir", v626 == 1, v502 == 1),
    .fsi(41, "kr", !is.na(m14) & m14 >= 4 & m14 < 98, bidx == 1),
    .fsi(43, "kr", !is.na(m46) & m46 >= 100 & m46 < 998, bidx == 1),
    .fsi(50, "kr", m15 >= 20 & m15 <= 39, !is.na(m15)),
    .fsi(51, "kr", m15 >= 20 & m15 <= 29, !is.na(m15)),
    .fsi(54, "kr", m17 == 1, !is.na(m17)),
    .fsi(55, "kr", !is.na(m17) & m17 == 1, !is.na(m15) & m15 >= 30 & m15 <= 39),
    .fsi(56, "kr", !is.na(m17) & m17 == 1, !is.na(m15) & m15 >= 20 & m15 <= 29),
    .fsi(57, "kr", !!full, !!c1223),
    .fsi(59, "kr", !!vax("h2"), !!c1223),
    .fsi(60, "kr", !!polio3, !!c1223),
    .fsi(61, "kr", !!dpt3, !!c1223),
    .fsi(62, "kr", !!vax("h9"), !!c1223),
    .fsi(81, "pr", hc70 < -200, hv103 == 1 & !is.na(hc70) & hc70 < 9996),
    .fsi(82, "pr", hc72 < -200, hv103 == 1 & !is.na(hc72) & hc72 < 9996),
    .fsi(83, "pr", hc72 < -300, hv103 == 1 & !is.na(hc72) & hc72 < 9996),
    .fsi(84, "pr", hc71 < -200, hv103 == 1 & !is.na(hc71) & hc71 < 9996),
    .fsi(85, "pr", hc72 > 200, hv103 == 1 & !is.na(hc72) & hc72 < 9996),
    .fsi(86, "ir", v445 < 1850, !is.na(v445) & v445 >= 1200 & v445 < 6000 & (is.na(v213) | v213 != 1) & (is.na(v222) | v222 >= 2)),
    .fsi(87, "menb", hb40 < 1850, hv103 == 1 & hv104 == 1 & mv012 <= 49 & !is.na(hb40) & hb40 >= 1200 & hb40 < 6000),
    .fsi(88, "ir", v445 >= 2500, !is.na(v445) & v445 >= 1200 & v445 < 6000 & (is.na(v213) | v213 != 1) & (is.na(v222) | v222 >= 2)),
    .fsi(89, "menb", hb40 >= 2500, hv103 == 1 & hv104 == 1 & mv012 <= 49 & !is.na(hb40) & hb40 >= 1200 & hb40 < 6000),
    .fsi(92, "pr", hc57 %in% 1:3, hv103 == 1 & hc1 >= 6 & hc1 <= 59 & hc57 %in% 1:4),
    .fsi(93, "ir", v457 %in% 1:3, (is.na(v213) | v213 != 1) & v457 %in% 1:4),
    .fsi(94, "ir", v457 %in% 1:3, !is.na(v213) & v213 == 1 & v457 %in% 1:4),
    .fsi(95, "ir", v457 %in% 1:3, v457 %in% 1:4),
    .fsi(97, "menb", hb57 %in% 1:3, hv103 == 1 & hv104 == 1 & mv012 >= 15 & mv012 <= 49 & !is.na(hb57) & hb57 %in% 1:4),
    .fsi(119, "ir", (!is.na(v743a) & v743a %in% 1:2) | (!is.na(v743b) & v743b %in% 1:2) | (!is.na(v743d) & v743d %in% 1:2), v502 == 1 & !is.na(v743a)),
    .fsi(125, "dv", (!is.na(d106) & d106 == 1) | (!is.na(d107) & d107 == 1) | (!is.na(d108) & d108 == 1), v044 == 1 & v502 > 0),
    .fsi(128, "ir", v463z == 0, !is.na(v463z)),
    .fsi(129, "mr", mv463z == 0, mv012 < 50 & !is.na(mv463z))
  )
  names(defs) <- vapply(defs, function(d) as.character(d$id), character(1))
  structure(defs, derived = list())
}

# Survey variables referenced inside quoted indicator definitions
utils::globalVariables(unique(unlist(lapply(.nfhs3_fs_defs(), function(d) c(all.vars(d$value), all.vars(d$pop))))))
