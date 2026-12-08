#' Calculate REMIND inputs from remind-mfa output
#'
#' Turns the material flows of remind-mfa (see [readMFA()]) into the quantities
#' REMIND uses.
#'
#' @md
#' @param subtype One of
#'   - `steel_production`: crude steel production of REMIND's steel subsectors
#'     (Gt/yr). `ue_steel_primary` is steel made from iron ore, in basic oxygen
#'     furnaces and in electric arc furnaces charged with direct reduced iron;
#'     `ue_steel_secondary` is steel from electric arc furnaces charged with
#'     scrap.
#'   - `steel_secondary_max_share`: upper limit of the share of
#'     `ue_steel_secondary` in total steel production (fraction), weighted by
#'     total steel production.
#' @param scenarios Scenarios to return, or `NULL` (default) for all scenarios of
#'   [convertMFA()]. Shortcuts such as `SSPs` are resolved.
#'
#' @return A list with a [`magpie`][magclass::magclass] object `x` with ISO
#'   countries in the first dimension, years in the second, and scenario (and
#'   `pf` for `steel_production`) in the third, plus `weight`, `unit` and
#'   `description`.
#'
#' @author Tobias Diez
#'
#' @seealso [readMFA()], [calcOutput()]
#' @export
calcMFA <- function(subtype, scenarios = NULL) {
  # read a variable of remind-mfa, dropping its name from the third dimension
  readVariable <- function(variable) {
    x <- collapseDim(readSource("MFA", subtype = variable), dim = "variable")
    if (!is.null(scenarios)) {
      x <- x[, , mrdrivers::toolReplaceShortcuts(scenarios)]
    }
    return(x)
  }

  steelProduction <- function() {
    # crude steel by route, t/yr -> Gt/yr
    routes <- list(
      ue_steel_primary = c("steel_production_bof", "steel_production_eaf_dri"),
      ue_steel_secondary = "steel_production_eaf_scrap"
    )
    production <- lapply(names(routes), function(pf) {
      x <- Reduce(`+`, lapply(routes[[pf]], readVariable)) * 1e-9
      return(add_dimension(x, dim = 3.2, add = "pf", nm = pf))
    })
    return(mbind(production))
  }

  switchboard <- list(
    steel_production = function() {
      list(x = steelProduction(),
           weight = NULL,
           unit = "Gt steel/yr",
           description = "Primary and secondary crude steel production from remind-mfa")
    },
    steel_secondary_max_share = function() {
      # TODO: Currently, remind-mfa limits the scrap in the metallic input of steel production:
      # scrap input <= steel_max_scrap_share * metallic input. 
      # In REMIND, we currently need the upper limit of the share of ue_steel_secondary in production.
      # This currently works since steelProduction() maps the scrap route to
      # ue_steel_secondary and the ore route to ue_steel_primary, but once this changes we need to
      # rethink the mapping here.
      share <- readVariable("steel_max_scrap_share")
      production <- dimSums(steelProduction(), dim = "pf")
      if (!identical(getYears(share), getYears(production))) {
        stop("remind-mfa exports steel_max_scrap_share and steel production for different years")
      }
      list(x = share,
           weight = production,
           unit = "fraction",
           description = "Maximum share of secondary steel in total steel production from remind-mfa")
    }
  )

  if (!subtype %in% names(switchboard)) {
    stop(paste("Invalid subtype -- supported subtypes are:",
               paste(names(switchboard), collapse = ", ")))
  }
  return(switchboard[[subtype]]())
}
