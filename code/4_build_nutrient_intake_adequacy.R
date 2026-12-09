# This step builds nutrient_intake_adequacy.csv: one row per household member of
# the SUSENAS March 2020 sample (22,488 persons), with the person's daily intake
# of 18 nutrients from all foods and from aquatic foods, the reference intake for
# the person's own sex, age, pregnancy and lactation group, the intake as a
# percent of that reference, and whether the reference is met.
# Run order: 1_build_indonesia_fct_aquatic.R and 1_build_indonesia_fct_nonaquatic.R,
# then 2_build_indonesia_fct_complete.R, then 3_build_blok41_fct_joined.R,
# then this script. It leaves two
# objects in the environment: nutrient_intake,
# the household's daily nutrient yield from non-aquatic and from aquatic foods
# (one row per household and source, not written to a file), and
# nutrient_adequacy, the table of the file.
#
# Name: Farid Annam
# Affiliation: Harvard T.H. Chan School of Public Health
# For: north_maluku
# Date updated: 12/8/2026
###################################################################################################################
# Inputs:
#   2_process/2_data/blok41_fct_joined.csv          food records with the FCT nutrients per 100 g edible portion
#   1_input/1_susenas/kor20ind_1.dbf                persons: member number, sex, birth month and year, age in
#                                                   completed years, line number of the mother (R601)
#   1_input/1_susenas/kor20ind_2.dbf                persons: currently pregnant (R1606), child still breastfed (R1418A)
#   1_input/1_susenas/kor20rt.dbf                   households: district, area type, members, weight
#   1_input/4_dri/dri_reference.xlsx, sheet akg_macro
#                                                   AKG 2019: energy, protein, fat, carbohydrate and fibre per
#                                                   day by life-stage group, with the pregnancy and lactation additions
#   1_input/4_dri/dri_reference.xlsx, sheet nih_micro
#                                                   NIH tables of the NASEM Dietary Reference Intakes: RDAs and AIs
#                                                   by life-stage group, infants, pregnancy and lactation included
# Output (to 2_process/2_data):
#   nutrient_intake_adequacy.csv     22,488 persons x 107 columns: 14 descriptive columns (household, member,
#                                    district, area type, members, weight, sex, age in months, age in years,
#                                    pregnant, lactating, age_group_akg, age_group_nih, share), then for each
#                                    of the 18 nutrients the intake per day from all foods, the intake from
#                                    aquatic foods, the reference, the percent met and met: the five
#                                    macronutrients first (carbohydrate, energy, fat, fibre, protein), then
#                                    the thirteen micronutrients (calcium, copper, DHA+EPA, iron, niacin,
#                                    phosphorus, potassium, riboflavin, sodium, thiamin, vitamin A, vitamin C,
#                                    zinc), each set in alphabetical order
#
# Method:
#  1. Household yield. Per food record: edible grams = quantity x grams per unit x bdd_pct / 100;
#     nutrient = edible grams x value per 100 g / 100. Summed over the household's records and
#     divided by 7: the household's nutrient yield per day, from all foods and from the aquatic
#     foods alone (SUSENAS 17 to 51, the IKAN group). Vitamin A is retinol activity equivalents,
#     retinol + beta-carotene / 12 (Food and Nutrition Board, 2001); the panel carries no other
#     carotenoid, so the RAE is a slight lower bound.
#  2. Two labels per person, one for each standard, in that standard's own age groups; no value is
#     averaged or moved between the standards. age_group_akg is the AKG 2019 group of the person's
#     sex and age as printed (21 groups: infants 0-5 and 6-11 months, children 1-3, 4-6 and 7-9
#     years, then males or females 10-12, 13-15, 16-18, 19-29, 30-49, 50-64, 65-80 and over 80
#     years). age_group_nih is the NIH group of the person's sex, age, pregnancy and lactation
#     (22 groups: infants 0-6 and 7-12 months, children 1-3 and 4-8 years, males or females 9-13,
#     14-18, 19-30, 31-50, 51-70 and over 70 years, and Pregnancy and Lactation 14-18, 19-30 and
#     31-50 years). Both standards cut infants at completed month 6: months 0-5 are the first
#     infant group of each standard, months 6-11 the second. The same tables stand in the DRI
#     workbook, sheet age_range, sections 4a and 4b.
#  3. Share of consumption. SUSENAS records food for the household, not for persons. The
#     household's yield is divided among its members in proportion to each member's energy
#     requirement (adult equivalents): the AKG 2019 energy of the member's age_group_akg, the
#     pregnancy and lactation additions included. The rule is the same for every member, infants
#     included. The shares of a household sum to 1.
#  4. Intake = share x household yield, for every nutrient, from all foods and from aquatic foods.
#  5. References. The five macronutrients (energy, protein, fat, carbohydrate, fibre) take the AKG
#     2019 value of age_group_akg plus the additions of 6 and 7. The twelve vitamins and minerals
#     take the NIH value of age_group_nih from sheet nih_micro: RDAs, or AIs for potassium and
#     sodium, and for infants the AIs of breastfed infants (iron and zinc of 7-12 months are RDAs).
#     DHA+EPA has no value in either standard and takes two references, 250 mg (FAO/WHO 2010,
#     EFSA 2010) and 500 mg, for every person.
#  6. Pregnancy (R1606 = 1). AKG sets additions per trimester and the survey does not record the
#     trimester, so the mean of the three trimester additions is added to the woman's own group:
#     energy +260 kcal, protein +13.67 g, fat +2.3 g, carbohydrate +35 g, fibre +3.67 g. NIH sets
#     full values: age_group_nih is the Pregnancy group of her age, and nothing is added.
#  7. Lactation. The survey does not ask a woman whether she breastfeeds. A woman is lactating
#     when a child in the household is still breastfed (R1418A = 1), she is listed as the child's
#     mother (R601), and the child is under 12 months by age in months. AKG sets additions per
#     stage of lactation and the survey does not record the stage, so the mean of the two stage
#     additions is added: energy +365 kcal, protein +17.5 g, fat +2.2 g, carbohydrate +50 g, fibre
#     +5.5 g. NIH: age_group_nih is the Lactation group of her age. A woman who is pregnant and
#     lactating takes both AKG additions and the NIH Pregnancy group.
#  8. Age. age_years is the age in completed years at the interview (R407) for everyone. age_month
#     counts the months from the birth month and year (R406B, R406C) to March 2020, never past
#     age_years x 12 + 11. Where the birth month is not known (BPS code 98, 371 persons), the
#     earliest month the birth year allows: age_years x 12 + 3 when the age is below the
#     difference of the years (the birthday had not come by the interview), age_years x 12
#     otherwise. The day of birth is not used. The same rule stands in the DRI workbook, sheet
#     age_range, section 3. age_month decides the infant groups and the lactation criterion.
#  9. Infants are treated like every other group: intake, reference, percent and flag. The infant
#     values of both standards describe breastfed infants, so the comparison with a share of
#     household food is a formal one, and the infant rows describe that share, not what the
#     infant eats.
# 10. Percent met = intake / reference x 100, uncapped. Met = intake >= reference. A cap at 100
#     belongs to a mean across nutrients and is applied in the analysis, not here. Where a standard
#     sets a reference of 0, the AKG 2019 fibre of infants 0 to 5 months (179 persons), the reference
#     counts as met whatever the intake: percent met is 100 and met is TRUE. No cell of the file is blank.
#  - Column names carry the unit: nutrient_unit_day for the intake from all foods,
#    nutrient_unit_day_aquatic for the intake from aquatic foods; nutrient_unit_akg, nutrient_unit_rda
#    or nutrient_unit_ai for the reference; nutrient_met_pct; nutrient_met. Vitamins and DHA+EPA are
#    written as one word (vitamina, vitaminc, dhaepa). Copper is converted from mg to mcg and
#    DHA+EPA from g to mg to match the references.
#  - Full precision throughout, in the file too: nothing is rounded, so that every later
#    calculation starts from the precise values and rounds only when it writes.
# The script stops on any unexpected condition instead of passing it through.

# clear workspace
rm(list = ls())
graphics.off()

# libraries
library(tidyverse)
library(readxl)
library(foreign)

# directories
root        <- "~/Desktop/north_maluku"
susenas_dir <- file.path(root, "1_input/1_susenas")
proc_dir    <- file.path(root, "2_process/2_data")
dri_file    <- file.path(root, "1_input/4_dri/dri_reference.xlsx")
out_dir     <- proc_dir
survey_year <- 2020; survey_month <- 3                                   # SUSENAS March 2020

# the 18 nutrients in the order of the file (the five macronutrients, then the thirteen micronutrients with DHA+EPA
# among them, each set alphabetical): FCT column (per 100 g), unit of the file, the standard that sets the
# reference (akg, rda, ai), the reference column in that standard's sheet, and the factor that brings the FCT
# unit to the reference unit
nutr <- tribble(
  ~name,          ~fct_col,              ~unit,  ~standard, ~ref_col,               ~factor,
  "carbohydrate", "carbohydrate_g_100g", "g",    "akg",     "carbohydrate_g",       1,
  "energy",       "energy_kcal_100g",    "kcal", "akg",     "energy_kcal",          1,
  "fat",          "fat_g_100g",          "g",    "akg",     "fat_g",                1,
  "fiber",        "fiber_g_100g",        "g",    "akg",     "fibre_g",              1,
  "protein",      "protein_g_100g",      "g",    "akg",     "protein_g",            1,
  "calcium",      "calcium_mg_100g",     "mg",   "rda",     "calcium_mg_rda",       1,
  "copper",       "copper_mg_100g",      "mcg",  "rda",     "copper_mcg_rda",       1000,
  "dhaepa",       "dha_epa_g_100g",      "mg",   "ai",      NA,                     1000,
  "iron",         "iron_mg_100g",        "mg",   "rda",     "iron_mg_rda",          1,
  "niacin",       "niacin_mg_100g",      "mg",   "rda",     "vitaminb3_mg_ne_rda",  1,
  "phosphorus",   "phosphorus_mg_100g",  "mg",   "rda",     "phosphorus_mg_rda",    1,
  "potassium",    "potassium_mg_100g",   "mg",   "ai",      "potassium_mg_ai",      1,
  "riboflavin",   "riboflavin_mg_100g",  "mg",   "rda",     "vitaminb2_mg_rda",     1,
  "sodium",       "sodium_mg_100g",      "mg",   "ai",      "sodium_mg_ai",         1,
  "thiamin",      "thiamin_mg_100g",     "mg",   "rda",     "vitaminb1_mg_rda",     1,
  "vitamina",     "vitamina_mcg_100g",   "mcg",  "rda",     "vitamina_mcg_rae_rda", 1,
  "vitaminc",     "vitamin_c_mg_100g",   "mg",   "rda",     "vitaminc_mg_rda",      1,
  "zinc",         "zinc_mg_100g",        "mg",   "rda",     "zinc_mg_rda",          1) %>%
  mutate(day = paste0(name, "_", unit, "_day"))
dhaepa_refs <- c(250, 500)                                               # mg per day, two analyses
akg_names   <- nutr$name[nutr$standard == "akg"]
nih_names   <- nutr$name[nutr$standard %in% c("rda", "ai") & nutr$name != "dhaepa"]

###################################################################################################################
## 1. Household nutrient yield per day, from all foods and from aquatic foods, from the food records

joined <- read_csv(file.path(proc_dir, "blok41_fct_joined.csv"), progress = FALSE,
                   col_types = cols(.default = col_double(), coicop = col_character(),
                                    susenas_item = col_character(), food_group = col_character(),
                                    unit = col_character(), sample_id = col_character(),
                                    hh_id = col_character(), primary_sampling_unit = col_character(),
                                    secondary_sampling_unit = col_character(), strata = col_character(),
                                    hh_id_data_link = col_character())) %>%
  mutate(vitamina_mcg_100g = retinol_mcg_100g + beta_carotene_mcg_100g / 12)   # retinol activity equivalents
stopifnot(nrow(joined) == 146636, all(nutr$fct_col %in% names(joined)),
          !any(is.na(joined$grams_per_unit)), !any(is.na(joined$bdd_pct)), !any(is.na(joined[nutr$fct_col])),
          all(joined$food_item_id_urut %in% 2:182),                             # foods only: no category header
          !any(joined$food_item_id_urut %in% c(8, 16, 52, 62, 72, 98, 106, 120, 125, 133, 146, 151)))

# the yield columns: the 18 nutrients in the FCT units except copper (mcg) and DHA+EPA (mg); named nutrient_unit_hh_day
yield_cols    <- setNames(nutr$fct_col, str_replace(nutr$day, "_day$", "_hh_day"))
yield_factor  <- setNames(nutr$factor, names(yield_cols))
source_levels <- c("non_aquatic", "aquatic")

# the source of every record: the aquatic foods are SUSENAS 17 to 51 (the IKAN group), every other food is non-aquatic
records <- joined %>%
  mutate(edible_g = volume_weekly_hh_total * grams_per_unit * bdd_pct / 100,
         source = ifelse(food_item_id_urut %in% 17:51, "aquatic", "non_aquatic"))
for (cn in names(yield_cols))
  records[[cn]] <- records$edible_g * records[[yield_cols[[cn]]]] / 100 / 7 * yield_factor[[cn]]   # per day

hh_yield <- records %>% group_by(renum = hh_id_data_link, hh_members) %>%
  summarise(across(all_of(names(yield_cols)), sum), .groups = "drop")
stopifnot(nrow(hh_yield) == 5280, !any(duplicated(hh_yield$renum)), !any(is.na(hh_yield)))
by_source <- expand_grid(renum = hh_yield$renum, source = source_levels) %>%      # two rows per household, zero where nothing
  left_join(records %>% group_by(renum = hh_id_data_link, source) %>%
              summarise(across(all_of(names(yield_cols)), sum), .groups = "drop"), by = c("renum", "source")) %>%
  mutate(across(all_of(names(yield_cols)), ~ replace_na(.x, 0)))
sums  <- by_source %>% group_by(renum) %>% summarise(across(all_of(names(yield_cols)), sum), .groups = "drop") %>% arrange(renum)
whole <- hh_yield %>% arrange(renum)
stopifnot(identical(sums$renum, whole$renum),
          all(sapply(names(yield_cols), function(v) isTRUE(all.equal(sums[[v]], whole[[v]], tolerance = 1e-9)))))
aq_yield <- by_source %>% filter(source == "aquatic") %>% arrange(renum)         # one row per household, zero without aquatic foods
stopifnot(nrow(aq_yield) == 5280, identical(aq_yield$renum, whole$renum),
          all(sapply(names(yield_cols), function(v) all(aq_yield[[v]] <= whole[[v]] * (1 + 1e-12) + 1e-12))))
cat("1. Yield: 146,636 food records ->", nrow(hh_yield), "households per day;",
    sprintf("%.1f%% of energy from aquatic foods (unweighted);", 100 * sum(aq_yield$energy_kcal_hh_day) / sum(whole$energy_kcal_hh_day)),
    sum(aq_yield$energy_kcal_hh_day > 0), "households with aquatic foods\n")

###################################################################################################################
## 2. Persons: sex, age in years and months, pregnancy, lactation, and their household

ind1 <- read.dbf(file.path(susenas_dir, "kor20ind_1.dbf"), as.is = TRUE)
ind2 <- read.dbf(file.path(susenas_dir, "kor20ind_2.dbf"), as.is = TRUE)
rt   <- read.dbf(file.path(susenas_dir, "kor20rt.dbf"),    as.is = TRUE)
stopifnot(all(ind2$R1606 %in% c(0, 1, 5)), all(ind2$R1418A %in% c(0, 1, 5)))   # 0 not asked, 1 yes, 5 no

persons <- ind1 %>%
  transmute(renum = as.character(RENUM), member_no = R401,
            sex = case_when(R405 == 1 ~ "male", R405 == 2 ~ "female"),
            birth_month = R406B, birth_year = R406C, age_years = R407, mother_no = R601) %>%
  left_join(ind2 %>% transmute(renum = as.character(RENUM), member_no = R401,
                               pregnant = R1606 == 1, breastfed = R1418A == 1), by = c("renum", "member_no")) %>%
  left_join(rt %>% transmute(renum = as.character(RENUM), district = R102, urban_rural = R105,
                             hh_members = R301, weight_hh = FWT), by = "renum") %>%
  # age in months: from the birth month and year to the survey month, never past the year of age; where the
  # month is not known (98), the earliest month the birth year allows
  mutate(age_case  = case_when(birth_month %in% 1:12 ~ "month reported",
                               birth_month == 98 & age_years < survey_year - birth_year ~ "month unknown, birthday not reached",
                               birth_month == 98 ~ "month unknown, birthday reached"),
         age_month = case_when(age_case == "month reported" ~
                                 pmin((survey_year - birth_year) * 12 + (survey_month - birth_month), age_years * 12 + 11),
                               age_case == "month unknown, birthday not reached" ~ age_years * 12 + 3,
                               TRUE ~ age_years * 12))
stopifnot(nrow(persons) == 22488, !any(duplicated(persons[c("renum", "member_no")])),
          !any(is.na(persons$sex)), !any(is.na(persons$age_years)), !any(is.na(persons$pregnant)),
          !any(is.na(persons$weight_hh)), all(persons$renum %in% hh_yield$renum),
          isTRUE(all.equal(sum(persons$weight_hh), 1272980, tolerance = 1e-6)),      # weighted persons = population
          all(hh_yield$hh_members[match(persons$renum, hh_yield$renum)] == persons$hh_members),
          all(persons$birth_month %in% c(1:12, 98)), !any(is.na(persons$age_case)),
          all(persons$age_month >= persons$age_years * 12), all(persons$age_month <= persons$age_years * 12 + 11),
          identical(as.integer(table(persons$age_case)[c("month reported", "month unknown, birthday not reached", "month unknown, birthday reached")]),
                    c(22117L, 130L, 241L)))                                          # sheet age_range, section 3

# lactation: the mother (R601) of a child who is still breastfed and under 12 months
nursing <- persons %>% filter(breastfed, age_month < 12, mother_no > 0) %>% distinct(renum, member_no = mother_no)
persons <- persons %>% mutate(lactating = paste(renum, member_no) %in% paste(nursing$renum, nursing$member_no))
stopifnot(nrow(nursing) == sum(persons$lactating), all(persons$sex[persons$lactating] == "female"),
          sum(persons$pregnant) == 179, sum(persons$lactating) == 336, sum(persons$pregnant & persons$lactating) == 1,
          sum(persons$age_years == 0 & persons$age_month <= 5) == 179, sum(persons$age_years == 0 & persons$age_month >= 6) == 242)
cat("2. Persons:", nrow(persons), "in", n_distinct(persons$renum), "households;", sum(persons$pregnant), "pregnant,",
    sum(persons$lactating), "lactating (", sum(persons$pregnant & persons$lactating), "both );",
    sum(persons$birth_month == 98), "birth months not known;", sum(persons$age_years == 0), "infants\n")

###################################################################################################################
## 3. The AKG label, the macronutrient references, and the share of consumption

akg <- read_xlsx(dri_file, sheet = "akg_macro") %>%
  select(group, sex, basis, all_of(nutr$ref_col[nutr$standard == "akg"]))
stopifnot(nrow(akg) == 26, !any(duplicated(akg$group)), all(akg$basis %in% c("value", "addition")), !any(is.na(akg[-(1:3)])),
          sum(akg$basis == "value") == 21)
akg_ref <- setNames(nutr$ref_col[nutr$standard == "akg"], akg_names)        # file name -> sheet column
akg_row <- function(group) akg[match(group, akg$group), unname(akg_ref)]

# the AKG group of every person, as printed: months for infants, completed years otherwise, by sex from 10 years
akg_group <- function(age, months, sex) {
  S <- ifelse(sex == "male", "Males", "Females")
  case_when(age < 1 & months <= 5 ~ "Infants 0 to 5 months", age < 1 ~ "Infants 6 to 11 months",
            age <= 3 ~ "Children 1 to 3 years", age <= 6 ~ "Children 4 to 6 years", age <= 9 ~ "Children 7 to 9 years",
            age <= 12 ~ paste(S, "10 to 12 years"), age <= 15 ~ paste(S, "13 to 15 years"), age <= 18 ~ paste(S, "16 to 18 years"),
            age <= 29 ~ paste(S, "19 to 29 years"), age <= 49 ~ paste(S, "30 to 49 years"), age <= 64 ~ paste(S, "50 to 64 years"),
            age <= 80 ~ paste(S, "65 to 80 years"), TRUE ~ paste(S, "over 80 years"))
}
persons <- persons %>% mutate(age_group_akg = akg_group(age_years, age_month, sex))
stopifnot(all(persons$age_group_akg %in% akg$group[akg$basis == "value"]), n_distinct(persons$age_group_akg) == 21)

# the reference of a person: the value of the person's group, plus the mean of the three trimester additions when
# pregnant, plus the mean of the two lactation additions when lactating (the survey records neither the trimester
# nor the stage); a woman who is pregnant and lactating takes both
preg_add <- (akg_row("Pregnancy, trimester 1") + akg_row("Pregnancy, trimester 2") + akg_row("Pregnancy, trimester 3")) / 3
lact_add <- (akg_row("Lactation, first 6 months") + akg_row("Lactation, second 6 months")) / 2
same_as <- function(x, e) isTRUE(all.equal(unlist(x)[names(e)], e))        # compared by name, sheet age_range section 5
stopifnot(same_as(preg_add, c(energy_kcal = 260, protein_g = 41 / 3, fat_g = 2.3, carbohydrate_g = 35, fibre_g = 11 / 3)),
          same_as(lact_add, c(energy_kcal = 365, protein_g = 17.5, fat_g = 2.2, carbohydrate_g = 50, fibre_g = 5.5)))
akg_req <- akg_row(persons$age_group_akg) +
  as.matrix(preg_add)[rep(1, nrow(persons)), ] * persons$pregnant +
  as.matrix(lact_add)[rep(1, nrow(persons)), ] * persons$lactating
names(akg_req) <- akg_names
stopifnot(nrow(akg_req) == nrow(persons), !any(is.na(akg_req)))
cat("3. AKG groups:", n_distinct(persons$age_group_akg), "; references from the printed values, additions of",
    preg_add$energy_kcal, "kcal (pregnancy) and", lact_add$energy_kcal, "kcal (lactation)\n")

# share of consumption: the member's energy requirement over the household's sum, the same rule for every member
persons <- persons %>%
  mutate(energy_weight = akg_req$energy) %>%
  group_by(renum) %>% mutate(share_of_consumption = energy_weight / sum(energy_weight)) %>% ungroup()
share_sum <- persons %>% group_by(renum) %>% summarise(s = sum(share_of_consumption), .groups = "drop")
stopifnot(all(is.finite(persons$share_of_consumption)), all(persons$share_of_consumption > 0), all(abs(share_sum$s - 1) < 1e-12))
cat("   shares sum to 1 in every household; every member has a share\n")

###################################################################################################################
## 4. The NIH label and the micronutrient references, from sheet nih_micro of the DRI workbook

nih <- read_xlsx(dri_file, sheet = "nih_micro")
nih_cols <- nutr$ref_col[nutr$name %in% nih_names]
stopifnot(nrow(nih) == 22, all(nih_cols %in% names(nih)), !any(duplicated(nih$life_stage_group)),
          all(sapply(nih[nih_cols], is.numeric)), !any(is.na(nih[nih_cols])))

# the NIH group of every person: sex and age, and for women the Pregnancy or Lactation group of her age; a woman who
# is pregnant and lactating takes the Pregnancy group
nih_group <- function(age, months, sex, pregnant, lactating) {
  S <- ifelse(sex == "male", "Males", "Females")
  base <- case_when(age < 1 & months <= 5 ~ "Infants 0 to 6 months", age < 1 ~ "Infants 7 to 12 months",
                    age <= 3 ~ "Children 1 to 3 years", age <= 8 ~ "Children 4 to 8 years", age <= 13 ~ paste(S, "9 to 13 years"),
                    age <= 18 ~ paste(S, "14 to 18 years"), age <= 30 ~ paste(S, "19 to 30 years"), age <= 50 ~ paste(S, "31 to 50 years"),
                    age <= 70 ~ paste(S, "51 to 70 years"), TRUE ~ paste(S, "over 70 years"))
  band <- str_remove(base, "^(Males|Females) ")
  case_when(pregnant ~ paste("Pregnancy", band), lactating ~ paste("Lactation", band), TRUE ~ base)
}
persons <- persons %>% mutate(age_group_nih = nih_group(age_years, age_month, sex, pregnant, lactating))
stopifnot(all(persons$sex[persons$pregnant | persons$lactating] == "female"),
          all(persons$age_group_nih %in% nih$life_stage_group), n_distinct(persons$age_group_nih) == 22)
nih_req <- nih[match(persons$age_group_nih, nih$life_stage_group), nih_cols]
names(nih_req) <- nih_names
stopifnot(!any(is.na(nih_req)))
cat("4. NIH groups:", n_distinct(persons$age_group_nih), "; every person has a row of sheet nih_micro\n")
labels <- persons %>% count(age_group_akg, age_group_nih, name = "persons")
cat("   persons by the two labels (sample):\n"); print(as.data.frame(labels), row.names = FALSE)

###################################################################################################################
## 5. Intake from all foods and from aquatic foods, references, percent met and met, per person

hh_cols   <- str_replace(nutr$day, "_day$", "_hh_day")
intake    <- hh_yield[match(persons$renum, hh_yield$renum), hh_cols] * persons$share_of_consumption
intake_aq <- aq_yield[match(persons$renum, aq_yield$renum), hh_cols] * persons$share_of_consumption
names(intake) <- nutr$day; names(intake_aq) <- paste0(nutr$day, "_aquatic")
stopifnot(!any(is.na(intake)), !any(is.na(intake_aq)))
# checkpoint: the members' intakes add up to the household's yield, from all foods and from aquatic foods,
# nutrient by nutrient
back    <- bind_cols(renum = persons$renum, intake) %>%
  group_by(renum) %>% summarise(across(everything(), sum), .groups = "drop") %>% arrange(renum)
back_aq <- bind_cols(renum = persons$renum, intake_aq) %>%
  group_by(renum) %>% summarise(across(everything(), sum), .groups = "drop") %>% arrange(renum)
stopifnot(identical(back$renum, whole$renum), identical(back_aq$renum, aq_yield$renum))
for (cn in names(yield_cols))
  stopifnot(isTRUE(all.equal(back[[str_replace(cn, "_hh_day$", "_day")]], whole[[cn]], tolerance = 1e-9)),
            isTRUE(all.equal(back_aq[[str_replace(cn, "_hh_day$", "_day_aquatic")]], aq_yield[[cn]], tolerance = 1e-9)))

blocks <- list()
for (i in seq_len(nrow(nutr))) {
  nm <- nutr$name[i]; day <- intake[[nutr$day[i]]]
  refs <- if (nutr$standard[i] == "akg") list(akg = akg_req[[nm]])
          else if (nm == "dhaepa") list(ai_250 = rep(250, nrow(persons)), ai_500 = rep(500, nrow(persons)))
          else setNames(list(nih_req[[nm]]), nutr$standard[i])
  blk <- tibble(!!nutr$day[i] := day, !!paste0(nutr$day[i], "_aquatic") := intake_aq[[paste0(nutr$day[i], "_aquatic")]])
  for (r in names(refs)) {
    sfx <- if (nm == "dhaepa") str_remove(r, "^ai_") else ""
    blk[[paste0(nm, "_", nutr$unit[i], "_", r)]]          <- refs[[r]]
    blk[[paste0(nm, "_met_pct", if (sfx != "") paste0("_", sfx))]] <- ifelse(refs[[r]] > 0, day / refs[[r]] * 100, 100)   # a reference of 0 is met
    blk[[paste0(nm, "_met",     if (sfx != "") paste0("_", sfx))]] <- ifelse(refs[[r]] > 0, day >= refs[[r]], TRUE)
  }
  blocks[[nm]] <- blk
}

nutrient_adequacy <- persons %>%
  select(renum, member_no, district, urban_rural, hh_members, weight_hh, sex, age_month, age_years,
         pregnant, lactating, age_group_akg, age_group_nih, share_of_consumption) %>%
  bind_cols(blocks)
aq_cols  <- names(nutrient_adequacy)[str_detect(names(nutrient_adequacy), "_day_aquatic$")]
ref_cols <- names(nutrient_adequacy)[str_detect(names(nutrient_adequacy), "_(g|kcal|mg|mcg)_(akg|rda|ai|ai_250|ai_500)$")]
pct_cols <- names(nutrient_adequacy)[str_detect(names(nutrient_adequacy), "_met_pct")]
met_cols <- names(nutrient_adequacy)[str_detect(names(nutrient_adequacy), "_met($|_250$|_500$)")]
stopifnot(nrow(nutrient_adequacy) == 22488, ncol(nutrient_adequacy) == 14 + 5 * (nrow(nutr) - 1) + 8,
          length(aq_cols) == 18, length(ref_cols) == 19, length(pct_cols) == 19, length(met_cols) == 19,
          !any(is.na(nutrient_adequacy)),                                 # no blank cell: every person has everything
          # the only reference of 0 is the AKG fibre of infants 0 to 5 months (179 persons): met, percent 100
          identical(names(which(sapply(nutrient_adequacy[ref_cols], function(v) any(v == 0)))), "fiber_g_akg"),
          sum(nutrient_adequacy$fiber_g_akg == 0) == 179, all(nutrient_adequacy$age_group_akg[nutrient_adequacy$fiber_g_akg == 0] == "Infants 0 to 5 months"),
          all(nutrient_adequacy$fiber_met[nutrient_adequacy$fiber_g_akg == 0]), all(nutrient_adequacy$fiber_met_pct[nutrient_adequacy$fiber_g_akg == 0] == 100),
          all(nutrient_adequacy$energy_met == (nutrient_adequacy$energy_kcal_day >= nutrient_adequacy$energy_kcal_akg)),
          all(nutrient_adequacy$energy_kcal_day_aquatic <= nutrient_adequacy$energy_kcal_day * (1 + 1e-12) + 1e-12))

# nothing is rounded: the file carries full precision
write_csv(nutrient_adequacy, file.path(out_dir, "nutrient_intake_adequacy.csv"), na = "")
cat("5. Wrote nutrient_intake_adequacy.csv (", nrow(nutrient_adequacy), " x ", ncol(nutrient_adequacy), ")\n", sep = "")

# the household's daily yield by source (non-aquatic, aquatic), with the household's district, area type and size;
# kept in the environment as nutrient_intake, not written: the file carries each member's part of it
nutrient_intake <- by_source %>%
  left_join(persons %>% distinct(renum, district, urban_rural, hh_members), by = "renum") %>%
  mutate(source = factor(source, source_levels)) %>%
  select(renum, district, urban_rural, hh_members, source, all_of(names(yield_cols))) %>%
  arrange(renum, source) %>% mutate(source = as.character(source))
stopifnot(nrow(nutrient_intake) == 2 * 5280, !any(is.na(nutrient_intake)))
cat("   nutrient_intake: the household's daily yield by source (", nrow(nutrient_intake), " x ", ncol(nutrient_intake),
    "), kept in the environment, not written\n", sep = "")

# a glance at the result (not stored): weighted median percent met and share of persons meeting the reference, all ages
glance <- map_dfr(seq_along(pct_cols), function(i) {
  d <- nutrient_adequacy
  x <- d[[pct_cols[i]]]; o <- order(x); cw <- cumsum(d$weight_hh[o]) / sum(d$weight_hh)
  tibble(reference = pct_cols[i], median_pct_met = round(x[o][which(cw >= 0.5)[1]], 1),
         pct_persons_met = round(100 * sum(d$weight_hh * d[[met_cols[i]]]) / sum(d$weight_hh), 1))
})
print(as.data.frame(glance), row.names = FALSE)

rm(list = setdiff(ls(), c("nutrient_intake", "nutrient_adequacy")))
