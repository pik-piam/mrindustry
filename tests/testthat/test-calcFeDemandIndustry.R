# Specific energy (FE per unit of production) above which the FE and production data of a
# subsector do not fit together, in EJ/Gt for steel and cement and EJ/$tn value added for chemicals
# and otherInd.
maxSpecificEnergy <- c(
  # the iron and steel sector uses about 20 GJ/t on BF-BOF routes; 40 allows for old, inefficient
  # plants
  steel_primary = 40,
  # scrap EAFs use 1.5-2.5 GJ/t electricity; the split of steel electricity between the routes in
  # calcFeDemandIndustry doubles that, to about 5
  steel_secondary = 11,
  # about 4 GJ/t cement, but the subsector holds all non-metallic minerals (glass, ceramics,
  # lime), about 6.5 in 2020
  cement = 12,
  # about three times the median of the regions in 2020 (22)
  chemicals = 70,
  # about three times the median of the regions in 2020 (5)
  otherInd = 15
)

# Regions known to exceed the limits, with the reason. Remove a region once its data is fixed.
knownIssues <- list(
  steel_primary = c(
    # production matches worldsteel (100 Mt in 2020), but steel FE is 28-35 GJ/t of crude steel,
    # probably from coal-based DRI and small plants
    "IND",
    # remind-mfa counts the scrap of BOFs as secondary
    # steel, so primary production is 16-18 % below Wordsteel BOF production in 2005-2010
    "REF",
    # steel FE stays at 0.27-0.29 EJ while production halves (10 to 6 Mt), probably because it
    # includes ferroalloys from South Africa
    "SSA"
  ),
  steel_secondary = c(
    # only EAFs (2 Mt/yr), but remind-mfa caps the historic scrap share at 0.7 and puts 30 % into
    # primary steel; steel FE is 21-24 GJ/t, probably because it includes Norwegian ferroalloys
    "NEN",
    # steel electricity jumps sixfold from 2010 to 2015 (0.012 to 0.069 EJ) at similar EAF
    # production
    "SSA"
  ),
  cement = c(
    # production falls from 16 to 10 Mt from 2005 to 2010, while FE of all non-metallic minerals
    # falls by 13 %
    "UKI"
  ),
  chemicals = c(
    # value added doubles from 2005 to 2020 at constant FE, so 2005 value added is low
    "ECE",
    # value added nearly doubles from 2005 to 2020 while FE falls by a quarter
    "ECS",
    # FE is three to four times the world average per value added, probably energy-intensive
    # basic chemicals on cheap gas
    "REF"
  ),
  otherInd = c(
    # value added grows sixfold from 2005 to 2020, FE only 2.3-fold, so 2005 value added is low
    "IND",
    # FE is three to four times the world average per value added until 2030, probably because of
    # cheap, subsidised energy
    "MEA",
    # value added doubles from 2005 to 2020 at constant FE, so 2005 value added is low
    "REF",
    # value added triples from 2005 to 2020 at nearly constant FE, so 2005 value added is low
    "SSA"
  )
)


test_that("the specific energy of all subsectors is below a subsector-specific limit", {
  # needs the madrat source data, including the remind-mfa export of MFA_version.txt
  mfa <- madrat::getConfig("redirections", verbose = FALSE)[["MFA"]]
  if (is.null(mfa)) mfa <- file.path(madrat::getConfig("sourcefolder", verbose = FALSE), "MFA")
  skip_if_not(dir.exists(file.path(mfa, version)), "remind-mfa export not found in the source data")
  skip_if_not(dir.exists(file.path(madrat::getConfig("sourcefolder", verbose = FALSE), "IEA")),
              "IEA source data not found")

  # same call as in mrremind's fullREMIND, so that the cache is reused
  madrat::localConfig(regionmapping = "regionmapping_21_EU11.csv", .verbose = FALSE)
  feDemScen <- c("SSPs", "SSP2IndiaDEAs", "SSP2_lowEn", "SSP2_highDemDEU", "SSP2_NAV_all")
  x <- suppressWarnings(madrat::calcOutput("FeDemandIndustry", scenarios = feDemScen, signif = 4))
  # REMIND uses the data from 2005 on
  x <- x[, magclass::getYears(x, as.integer = TRUE) >= 2005, ]

  items <- magclass::getItems(x, dim = 3.2)
  fe <- function(pattern) magclass::dimSums(x[, , grep(pattern, items, value = TRUE)], dim = 3.2)
  ue <- function(subsector) magclass::collapseDim(x[, , paste0("ue_", subsector)], dim = 3.2)
  # FE of primary steel: all steel carriers except the electricity of secondary steel
  specificEnergy <- list(
    steel_primary = fe("^fe.*_steel(_primary)?$") / ue("steel_primary"),
    steel_secondary = fe("^fe.*_steel_secondary$") / ue("steel_secondary"),
    cement = fe("^fe.*_cement$") / ue("cement"),
    chemicals = fe("^fe.*_chemicals$") / ue("chemicals"),
    otherInd = fe("^fe.*_otherInd$") / ue("otherInd")
  )

  for (subsector in names(maxSpecificEnergy)) {
    values <- magclass::as.data.frame(specificEnergy[[subsector]])
    tooHigh <- values[!is.na(values$Value) & values$Value > maxSpecificEnergy[[subsector]], ]
    unexpected <- tooHigh[!tooHigh$Region %in% knownIssues[[subsector]], ]
    expect(nrow(unexpected) == 0,
           paste0("specific energy of ", subsector, " above ", maxSpecificEnergy[[subsector]], " in ",
                  paste0(unique(paste(unexpected$Region, unexpected$Year)), collapse = ", ")))
    fixed <- setdiff(knownIssues[[subsector]], tooHigh$Region)
    expect(length(fixed) == 0,
           paste0("specific energy of ", subsector, " no longer above the limit in ",
                  paste(fixed, collapse = ", "), "; remove them from knownIssues"))
  }
})
