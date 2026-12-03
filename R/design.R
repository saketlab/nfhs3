# weights are integers scaled by .NFHS3_WT_SCALE
.NFHS3_DESIGN <- list(
  individual = c(
    weight = "v005", psu = "s021", strata = "v022", state = "v024",
    res = "v025", sweight = "v005s"
  ),
  men = c(
    weight = "mv005", psu = "sm021", strata = "mv022", state = "mv024",
    res = "mv025", sweight = "mv005s"
  ),
  household = c(
    weight = "hv005", psu = "sh021", strata = "hv022", state = "hv024",
    res = "hv025", sweight = "hv005"
  )
)

.NFHS3_WT_SCALE <- 1e6


.NFHS3_STATE_VARS <- unname(vapply(.NFHS3_DESIGN, `[[`, character(1), "state"))
