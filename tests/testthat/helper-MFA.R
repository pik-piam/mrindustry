version <- readLines(system.file("extdata", "MFA_version.txt", package = "mrindustry"))
countries <- madrat::getISOlist()

# write <mfa>/<folder>/<run>/<file> as the mrindustry export of remind-mfa
writeRun <- function(mfa, run, file, lines, folder = version) {
  dir <- file.path(mfa, folder, run)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, file.path(dir, file))
}

# write a steel variable with the same value for all countries
writeSteel <- function(mfa, scenario, value, folder = version, variable = "steel_scrap", years = 2000) {
  rows <- expand.grid(country = countries, year = years, stringsAsFactors = FALSE)
  writeRun(mfa, paste0("steel_", scenario, "_iso249"), paste0(variable, ".csv"),
           c(paste0("Time,Region,", variable), paste0(rows$year, ",", rows$country, ",", value)),
           folder = folder)
}

writePlastics <- function(mfa) {
  writeRun(mfa, "plastics_SSP2_eu21", "hvc_production.csv",
           c("Time,Region,hvc_production", "2000,EWN,1", "2000,ESW,2"))
  writeRun(mfa, "plastics_SSP2_eu21", "p37_plasticWaste.csv",
           c("Time,Region,Polymer,p37_plasticWaste",
             "2000,EWN,PET,1", "2000,EWN,Other thermoplastics,2",
             "2000,ESW,PET,3", "2000,ESW,Other thermoplastics,4"))
}

readMFAFrom <- function(subtype, mfa, convert = FALSE) {
  madrat::localConfig(mainfolder = withr::local_tempdir(), verbosity = 0, .verbose = FALSE)
  madrat::redirectSource("MFA", target = mfa)
  withCallingHandlers(
    madrat::readSource("MFA", subtype = subtype, convert = convert),
    warning = function(w) {
      # madrat's dependency analysis warns about stuff that is not relevant here
      if (grepl("^Mapping in .* not found!$|could not be found in the scope of packages", conditionMessage(w))) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

# run calcOutput("MFA") on the remind-mfa export in `mfa`
calcMFAFrom <- function(subtype, mfa, ...) {
  madrat::localConfig(mainfolder = withr::local_tempdir(), verbosity = 0, .verbose = FALSE)
  madrat::redirectSource("MFA", target = mfa)
  suppressWarnings(madrat::calcOutput("MFA", subtype = subtype, aggregate = FALSE, ...))
}
