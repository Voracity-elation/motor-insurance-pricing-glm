#install.packages("CASdatasets")
#install.packages("CASdatasets", repos = "http://cas.uqam.ca/pub/R/", type = "source")
#install.packages("CASdatasets", repos = "http://dutangc.perso.math.cnrs.fr/RRepository/", type = "source")
R.version.string
Sys.which("make")
install.packages("CASdatasets", repos = "http://dutangc.perso.math.cnrs.fr/RRepository/", type = "source")
install.packages("CASdatasets", repos = "http://dutangc.free.fr/pub/RRepos/", type = "source")
install.packages(c("xts", "zoo", "sp", "dplyr", "ggplot2", "DBI", "RSQLite"))
install.packages("CASdatasets", repos = "http://dutangc.free.fr/pub/RRepos/", type = "source")
options(timeout = 600)
install.packages("CASdatasets", repos = "http://dutangc.free.fr/pub/RRepos/", type = "source")
library(CASdatasets)
options(timeout = 600)
install.packages("CASdatasets", repos = "https://cas.uqam.ca/pub/", type = "source")
install.packages("survival")
list.files("C:/Users/krish/AppData/Local/R/win-library/4.6", pattern = "^00LOCK")
unlink(list.files("C:/Users/krish/AppData/Local/R/win-library/4.6", pattern = "^00LOCK", full.names = TRUE), recursive = TRUE)
data(freMTPL2freq)
data(freMTPL2sev)
dim(freMTPL2freq)
dim(freMTPL2sev)
?as_tibble()
freq_raw <- as_tibble(freMTPL2freq)
freq_raw <- as_tibble(freMTPL2freq)
pkgs <- c("CASdatasets", "dplyr", "ggplot2", "DBI", "RSQLite")
invisible(lapply(pkgs, library, character.only = TRUE))
dim(freq_raw)
sev_raw <- as_tibble(freMTPL2sev)
nrow(freq_raw)
str(sev_raw)
is.na(sev_raw)
sum(sev_raw[2])
head(freq_raw)
summary(freq_raw);summary(sev_raw)
sum(duplicated(freq_raw));sum(duplicated(sev_raw))
names(freq_raw)
names(sev_raw)
ggplot(data = freq_raw, aes(x = Exposure)) +
  geom_histogram(bins = 50)

ggplot(data = sev_raw, aes(x = ClaimAmount)) +
  geom_histogram(bins = 50)
sum(freq_raw$Exposure>1);max(freq_raw$Exposure);min(freq_raw$Exposure)
# a minimum exposure is of 1 day and max is of 2.01 years
365*min(freq_raw$Exposure)
head(sev_raw)
ggplot(sev_raw,aes(x=ClaimAmount)) + geom_histogram(bins = 100)+scale_x_log10()
summary(sev_raw$ClaimAmount);quantile(sev_raw$ClaimAmount,c(0.5,0.9,0.99,0.999));sum(sev_raw$ClaimAmount>100000)
tail(sort(table(sev_raw$ClaimAmount), decreasing = TRUE), 5)
top41 <- head(sort(sev_raw$ClaimAmount, decreasing = TRUE), 41);top41
sum(top41) / sum(sev_raw$ClaimAmount)
cap <- 100000
sum(pmin(sev_raw$ClaimAmount, cap)) / sum(sev_raw$ClaimAmount)
sum(duplicated(freq_raw$IDpol))
mean(freq_raw$ClaimNb==0)
sum(is.na(freq_raw))
sum(is.na(sev_raw))
sum(freq_raw$Exposure>1 & freq_raw$Exposure<=1.08333)
?filter()
summary(freq_raw);summary(sev_raw);colSums(is.na(freq_raw));glimpse(freq_raw)
sum(freq_raw$ClaimNb[freq_raw$Exposure>1+1/12])
# Clean the policy table: keep raw data unchanged, work on a new object
freq <- freq_raw %>%
  filter(Exposure <= 1 + 1/12) %>%        # drop policies more than 1 month above 1 year
  mutate(Exposure = pmin(Exposure, 1))    # set the remaining ones above 1 to exactly 1
nrow(freq)                      # should be 677,991 - 451 = 677,540
max(freq$Exposure)              # should be 1
sum(freq_raw$ClaimNb) - sum(freq$ClaimNb)   # should be 25 (claims lost)
overall <- sum(freq_raw$ClaimNb) / sum(freq_raw$Exposure)
dropped <- freq_raw %>% filter(Exposure > 1 + 1/12)
dropped_freq <- sum(dropped$ClaimNb) / sum(dropped$Exposure)
c(overall = overall, dropped = dropped_freq)
DrivAgeBand = cut(freq$DrivAge,
                  breaks = c(17, 25, 35, 45, 55, 65, 100),
                  labels = c("18-25", "26-35", "36-45","46-55", "56-65", "66+"))

# Vehicle age bands: (-1,1] means 0 and 1; the top band is open-ended,
# so extreme values need no cap here
VehAgeBand = cut(freq$VehAge,breaks = c(-1, 1, 5, 10, 100),
                 labels = c("0-1", "2-5", "6-10", "11+"))

# VehPower as a factor (one coefficient per level in a GLM).
# Keep it numeric instead if you prefer a single slope.
VehPower = factor(freq$VehPower)

# Density is very skewed, so also keep a log version
LogDensity = log(freq$Density)


# ---- 2. Checks --------------------------------------------------------------
# Row count should be 677,991 - 451 = 677,540
nrow(freq)

# No value should have fallen outside the band breaks (both should be 0)
sum(is.na(DrivAgeBand))
sum(is.na(VehAgeBand))

# Policies per band: is every band big enough?
table(DrivAgeBand)
table(VehAgeBand)
table(VehPower)

# Band tables should add up to the row count
sum(table(DrivAgeBand))
sum(table(VehAgeBand))
# Keep only the claims of policies that survived the policy cleaning (rule 2)
sev <- sev_raw %>%
  mutate(IDpol = as.character(IDpol)) %>%
  filter(IDpol %in% as.character(freq$IDpol))
nrow(sev_raw)                        # claim records before
nrow(sev)                            # claim records after
nrow(sev_raw) - nrow(sev)            # records removed

# Claims whose policy isn't in the raw policy table at all (should be 0)
sum(!(as.character(sev_raw$IDpol) %in% as.character(freq_raw$IDpol)))

stopifnot(exists("freq_raw"), exists("sev_raw"), exists("freq"))

cap <- 152000   # provisional cap, to be confirmed
claims_by_policy <- sev %>%
  group_by(IDpol) %>%
  summarise(
    SevCount         = n(),
    TotalClaim       = sum(ClaimAmount),
    TotalClaimCapped = sum(pmin(ClaimAmount, cap)),
    .groups = "drop"
  ) %>%
  mutate(
    AvgClaim       = TotalClaim / SevCount,
    AvgClaimCapped = TotalClaimCapped / SevCount
  )

# 4.4 Checks on the aggregation
stopifnot(nrow(claims_by_policy) == n_distinct(sev$IDpol))   # one row per policy
stopifnot(!anyDuplicated(claims_by_policy$IDpol))
stopifnot(sum(claims_by_policy$SevCount) == nrow(sev))       # no records lost
stopifnot(isTRUE(all.equal(sum(claims_by_policy$TotalClaim),
                           sum(sev$ClaimAmount))))           # totals match

# 4.5 Cap comparison table (take this to your teacher)
caps <- c(16000, 50000, 100000, 152000, 500000)
cap_table <- data.frame(
  Cap             = caps,
  ClaimsAffected  = sapply(caps, function(k) sum(sev$ClaimAmount > k)),
  ShareOfCostKept = sapply(caps, function(k)
    round(sum(pmin(sev$ClaimAmount, k)) / sum(sev$ClaimAmount), 4))
)
print(cap_table)

#Section 5: consistency check ===========================================
# Does ClaimNb in the policy table match the number of claim records?

# Convert IDpol in freq to text so it matches the claims table
freq <- freq %>% mutate(IDpol = as.character(IDpol))

check <- freq %>%
  select(IDpol, ClaimNb) %>%
  left_join(claims_by_policy %>% select(IDpol, SevCount), by = "IDpol") %>%
  mutate(SevCount = coalesce(SevCount, 0L))

cat("\nPolicies where ClaimNb != number of claim records:",
    sum(check$ClaimNb != check$SevCount), "\n")
cat("ClaimNb > 0 but no claim record:",
    sum(check$ClaimNb > 0 & check$SevCount == 0), "\n")
cat("Claim record but ClaimNb = 0:",
    sum(check$ClaimNb == 0 & check$SevCount > 0), "\n")

# Size of the differences (negative = fewer claim records than ClaimNb)
table(check$SevCount - check$ClaimNb)

# Decision (edit after looking at the numbers above):
# keep every policy for the frequency model, and use only policies with
# claim records for the severity model. No rows are changed here.

# ==== Section 6: join tables =================================================
policy <- freq %>%
  left_join(claims_by_policy, by = "IDpol") %>%
  mutate(
    SevCount         = coalesce(SevCount, 0L),
    TotalClaim       = coalesce(TotalClaim, 0),
    TotalClaimCapped = coalesce(TotalClaimCapped, 0)
  )
# AvgClaim and AvgClaimCapped stay NA for policies with no claim records.
# That is correct: there is no average of nothing.

# ==== Section 7: final checks ================================================
stopifnot(nrow(policy) == nrow(freq))                       # join added no rows
stopifnot(!anyDuplicated(policy$IDpol))
stopifnot(all(policy$Exposure > 0 & policy$Exposure <= 1))
stopifnot(!anyNA(policy$TotalClaim))
stopifnot(isTRUE(all.equal(sum(policy$TotalClaim), sum(sev$ClaimAmount))))

# NAs should only be in the average claim columns
colSums(is.na(policy))

# Reconcile with the raw data
cat("\nRows:    ", nrow(freq_raw), "->", nrow(policy), "\n")
cat("Exposure:", sum(freq_raw$Exposure), "->", sum(policy$Exposure), "\n")
cat("Claims (ClaimNb):", sum(freq_raw$ClaimNb), "->", sum(policy$ClaimNb), "\n")
cat("Claim records:", nrow(sev_raw), "->", sum(policy$SevCount), "\n")

# Overall claim frequency (claims per policy-year). Is it plausible?
cat("Claim frequency:", round(sum(policy$ClaimNb) / sum(policy$Exposure), 4), "\n")
cap_table
sum(sev$ClaimAmount > cap)

sum(policy$TotalClaimCapped) / sum(policy$TotalClaim)
max(pmin(sev$ClaimAmount, cap))
# zero or negative claim amounts
sum(sev$ClaimAmount <= 0)

# orphan claims (IDpol not in policy table), should be 0
sum(!(as.character(sev_raw$IDpol) %in% as.character(freq_raw$IDpol)))

# most repeated claim amounts
sev %>% count(ClaimAmount, sort = TRUE) %>% head(10)
removed <- freq_raw %>%
  mutate(IDpol = as.character(IDpol)) %>%
  anti_join(freq, by = "IDpol")

nrow(removed)                     

removed %>% summarise(
  policies     = n(),
  exposure_gt1 = sum(Exposure > 1),
  exposure_le0 = sum(Exposure <= 0),
  exposure_sum = sum(Exposure),    
  claims       = sum(ClaimNb)      
)
removed %>% summarise(
  exposure_le0 = sum(Exposure <= 0),
  exposure_sum = sum(Exposure),
  claims       = sum(ClaimNb),
  max_exposure = max(Exposure)
) %>% as.data.frame()
sev <- sev %>% mutate(ClaimAmountCapped = pmin(ClaimAmount, cap))

stopifnot(isTRUE(all.equal(sum(sev$ClaimAmountCapped),
                           sum(policy$TotalClaimCapped))))
dir.create("data", showWarnings = FALSE)
#saveRDS(policy, "data/policy.rds")
#saveRDS(sev,    "data/sev_clean.rds")

# test that it reloads identically
#stopifnot(identical(readRDS("data/policy.rds"), policy))
nrow(policy);str(policy)
summary(policy)
summary(policy$Exposure)
table(policy$ClaimNb)
overall_freq <- sum(policy$ClaimNb)/sum(policy$Exposure)
overall_freq
checking <- policy %>% filter(ClaimNb>=5)
summary(checking)
policy_cap <- policy %>% mutate(ClaimNbCap=pmin(ClaimNb,4))
max(policy_cap$ClaimNbCap)
sum(policy_cap$ClaimNb)-sum(policy_cap$ClaimNbCap)
sum(policy_cap$ClaimNbCap)/sum(policy_cap$Exposure)
sum(policy$VehAge>30)
table(policy$VehAge[policy$VehAge > 30])
library(dplyr)

# Benchmarks (named so they don't clash with the column names below)
bench_raw <- sum(policy_cap$ClaimNb)    / sum(policy_cap$Exposure)
bench_cap <- sum(policy_cap$ClaimNbCap) / sum(policy_cap$Exposure)
#Create the bands
policy_cap <- policy_cap %>%
  mutate(
    DrivAge_band = cut(DrivAge,
                       breaks = c(17, 20, 25, 30, 35, 40, 45, 50, 55, 60, 65, 70, 75, Inf),
                       labels = c("18-20", "21-25", "26-30", "31-35", "36-40", "41-45",
                                  "46-50", "51-55", "56-60", "61-65", "66-70", "71-75", "76+")),
    
    VehPower_band = cut(VehPower,
                        breaks = c(3, 4, 5, 6, 7, 8, 9, Inf),
                        labels = c("4", "5", "6", "7", "8", "9", "10+")),
    
    BonusMalus_band = cut(BonusMalus,
                          breaks = c(49, 50, 60, 70, 80, 90, 100, Inf),
                          labels = c("50", "51-60", "61-70", "71-80", "81-90", "91-100", "100+")),
    
    Density_band = cut(Density,
                       breaks = unique(quantile(Density, probs = seq(0, 1, 0.1))),
                       include.lowest = TRUE),
    VehAge_band = cut(VehAge,
                      breaks = c(-1, 0, 2, 4, 6, 8, 10, 12, 15, 20, Inf),
                      labels = c("0", "1-2", "3-4", "5-6", "7-8", "9-10",
                                 "11-12", "13-15", "16-20", "21+")),
    )

# One helper so you don't retype the table four times (not a loop)
freq_table <- function(data, band) {
  data %>%
    group_by(across(all_of(band))) %>%
    summarise(policies   = n(),
              exposure   = sum(Exposure),
              claims_raw = sum(ClaimNb),
              claims_cap = sum(ClaimNbCap),
              .groups = "drop") %>%
    mutate(freq_raw = claims_raw / exposure,
           freq_cap = claims_cap / exposure,
           rel_raw  = freq_raw / bench_raw,
           rel_cap  = freq_cap / bench_cap)
}

# 3. Build the four tables
tab_drivage    <- freq_table(policy_cap, "DrivAge_band")
tab_vehpower   <- freq_table(policy_cap, "VehPower_band")
tab_bonusmalus <- freq_table(policy_cap, "BonusMalus_band")
tab_density    <- freq_table(policy_cap, "Density_band")

tab_drivage
tab_bonusmalus
levels(policy_cap$Density_band)
data
tab_vehpower;tab_density

tab_bonusmalus <- freq_table(policy_cap, "BonusMalus_band")
tab_density    <- freq_table(policy_cap, "Density_band")

print(tab_vehage,     width = Inf)
print(tab_bonusmalus, width = Inf)
tab_vehage     <- freq_table(policy_cap, "VehAge_band")
tab_bonusmalus <- freq_table(policy_cap, "BonusMalus_band")
tab_density    <- freq_table(policy_cap, "Density_band")

print(tab_vehage,     width = Inf)
print(tab_bonusmalus, width = Inf)
policy_cap %>%
  filter(BonusMalus >= 61, BonusMalus <= 90) %>%
  group_by(BonusMalus) %>%
  summarise(policies = n(),
            exposure = sum(Exposure),
            claims   = sum(ClaimNb),
            freq     = claims / exposure,
            .groups = "drop") %>%
  print(n = Inf)
tab_area     <- freq_table(policy_cap, "Area")
tab_vehgas   <- freq_table(policy_cap, "VehGas")
tab_vehbrand <- freq_table(policy_cap, "VehBrand")
tab_region   <- freq_table(policy_cap, "Region")

print(tab_area,     width = Inf)
print(tab_vehgas,   width = Inf)
print(tab_vehbrand, width = Inf)
print(tab_region,   width = Inf, n = Inf)

# Level with the most exposure = candidate base level
tab_area$Area[which.max(tab_area$exposure)]
tab_vehbrand$VehBrand[which.max(tab_vehbrand$exposure)]
tab_region$Region[which.max(tab_region$exposure)]
tab_vehgas$VehGas[which.max(tab_vehgas$exposure)]



# claude help
plot_freq <- function(tab, band, line = TRUE) {
  p <- ggplot(tab, aes(x = .data[[band]], y = freq_raw, group = 1)) +
    geom_point() +
    geom_hline(yintercept = bench_raw, linetype = "dashed") +
    labs(x = band, y = "Claim frequency (claims / exposure)") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  if (line) p <- p + geom_line()
  p
}

plot_freq(tab_drivage,    "DrivAge_band")
plot_freq(tab_vehage,     "VehAge_band")
plot_freq(tab_vehpower,   "VehPower_band")
plot_freq(tab_bonusmalus, "BonusMalus_band")
plot_freq(tab_density,    "Density_band")
plot_freq(tab_area,       "Area")
plot_freq(tab_vehgas,     "VehGas", line = FALSE)
plot_freq(tab_vehbrand,   "VehBrand", line = FALSE)
plot_freq(tab_region,     "Region", line = FALSE)

dens_check <- policy_cap %>%
  group_by(Density_band) %>%
  summarise(mean_density = mean(Density),
            freq = sum(ClaimNb) / sum(Exposure), .groups = "drop")

ggplot(dens_check, aes(log(mean_density), freq)) +
  geom_point() + geom_smooth(method = "lm", se = FALSE)
# BonusMalus vs age: average BonusMalus (exposure-weighted) per age band
policy_cap %>%
  group_by(DrivAge_band) %>%
  summarise(mean_BM = weighted.mean(BonusMalus, Exposure), .groups = "drop")

# Area vs Density: is Area just a grouping of Density?
policy_cap %>%
  group_by(Area) %>%
  summarise(min_dens = min(Density),
            median_dens = median(Density),
            max_dens = max(Density), .groups = "drop")

# Rank correlation between Area (A-F as 1-6) and log density
cor(as.integer(policy_cap$Area), log(policy_cap$Density), method = "spearman")
table(policy_cap$VehBrand, policy_cap$VehGas)
policy_cap <- policy_cap %>%
  mutate(DrivAge_band    = relevel(DrivAge_band,    ref = "51-55"),
         VehAge_band     = relevel(VehAge_band,     ref = "1-2"),
         VehPower_band   = relevel(VehPower_band,   ref = "6"),
         BonusMalus_band = relevel(BonusMalus_band, ref = "50"),
         VehGas          = relevel(VehGas,          ref = "Regular"),
         VehBrand        = relevel(VehBrand,        ref = "B1"),
         Region          = relevel(Region,          ref = "Centre"),
         Area            = relevel(Area,            ref = "C"))
set.seed(2026)
train_idx <- sample(nrow(policy_cap), size = 0.8 * nrow(policy_cap))
train <- policy_cap[train_idx, ]
test  <- policy_cap[-train_idx, ]
nrow(train); nrow(test)
library(dplyr)

# ---- 1. Turn continuous variables into banded factors ----
# Replace the breaks below with the bands you used in section B
policy <- policy %>%
  mutate(
    DrivAgeBand = cut(DrivAge,
                      breaks = c(17, 20, 22, 25, 28, 32, 37, 42, 47, 52, 57, 62, 72, Inf),
                      right = TRUE),          # 13 bands
    BonusMalusBand = cut(BonusMalus,
                         breaks = c(0, 50, 60, 70, 80, 100, 120, Inf),
                         right = TRUE),       # 7 bands, 50 on its own
    VehPowerBand = factor(ifelse(VehPower >= 10, "10+", as.character(VehPower))),
    VehAgeBand = cut(VehAge,
                     breaks = c(-1, 0, 1, 2, 3, 5, 7, 10, 15, 20, Inf),
                     right = TRUE),           # top bin = 21+
    Area = factor(Area),
    VehBrand = factor(VehBrand),
    VehGas = factor(VehGas),
    Region = factor(Region)
  )

# ---- 2. Set base levels (largest exposure = reference) ----
set_base <- function(f, exposure) {
  base <- names(which.max(tapply(exposure, f, sum)))
  relevel(f, ref = base)
}

policy <- policy %>%
  mutate(
    DrivAgeBand    = set_base(DrivAgeBand, Exposure),
    BonusMalusBand = set_base(BonusMalusBand, Exposure),
    VehPowerBand   = set_base(VehPowerBand, Exposure),
    VehAgeBand     = set_base(VehAgeBand, Exposure),
    Area           = set_base(Area, Exposure),
    VehBrand       = set_base(VehBrand, Exposure),
    VehGas         = set_base(VehGas, Exposure),
    Region         = set_base(Region, Exposure)
  )

# Check the base levels
sapply(policy[, c("DrivAgeBand","BonusMalusBand","VehPowerBand","VehAgeBand",
                  "Area","VehBrand","VehGas","Region")],
       function(f) levels(f)[1])

# ---- 3. Train/test split (70/30) ----
set.seed(2026)
n <- nrow(policy)
train_idx <- sample(seq_len(n), size = round(0.7 * n))

train <- policy[train_idx, ]
test  <- policy[-train_idx, ]

# ---- 4. Sanity checks ----
nrow(train); nrow(test)

# Overall frequency should be close in both (about 0.074)
sum(train$ClaimNb) / sum(train$Exposure)
sum(test$ClaimNb)  / sum(test$Exposure)

# Every factor level must appear in train
for (v in c("DrivAgeBand","BonusMalusBand","VehPowerBand","VehAgeBand",
            "Area","VehBrand","VehGas","Region")) {
  missing <- setdiff(levels(policy[[v]]), unique(as.character(train[[v]])))
  if (length(missing) > 0) cat(v, "missing in train:", missing, "\n")
}

# ---- 5. Save the split so both models use the same one ----
#saveRDS(train, "data/train.rds")
#saveRDS(test,  "data/test.rds")