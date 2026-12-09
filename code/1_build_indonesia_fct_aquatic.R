# This step builds the aquatic Indonesia food composition table
# (indonesia_fct_aquatic_food.csv) from the KKP fish book, and on the way the
# fish book seen from the SUSENAS side (fish_book_susenas.csv): one row per
# SUSENAS aquatic food, the IKAN header 16 plus the 35 aquatic foods 17 to 51,
# with the 21-column nutrient panel averaged over the KKP fish that stand behind
# each aquatic food, together with its linking file (linking_susenas_afcd.csv).
# A change in the KKP fish book or in the linking workbook reaches every output
# by running this step again. It leaves two objects in the environment:
# fish_book_susenas and fct_aquatic.
# Run order: 1_build_indonesia_fct_aquatic.R and 1_build_indonesia_fct_nonaquatic.R
# (either first), then 2_build_indonesia_fct_complete.R, then
# 3_build_blok41_fct_joined.R, then 4_build_nutrient_intake_adequacy.R.
# The leading number is the step.
#
# Name: Farid Annam
# Affiliation: Harvard T.H. Chan School of Public Health
# For: north_maluku
# Date updated: 12/8/2026
###################################################################################################################
# Inputs:
#   1_input/2_kkp/fish_book_afcd.csv          the KKP fish book: one row per KKP fish (87 rows: the 77 KKP
#                                             categories of 2020 plus the 10 fish behind the SUSENAS aquatic foods
#                                             that KKP does not record), with the 21-column panel per 100 g edible
#                                             portion, bdd as a fraction
#   1_input/2_kkp/linking_susenas_kkp.xlsx, sheet By SUSENAS item
#                                             which KKP fish belong to which SUSENAS aquatic food (169 rows)
#   1_input/2_kkp/linking_susenas_kkp.xlsx, sheet Food Prep
#                                             the 36 aquatic foods (the IKAN header 16 and foods 17 to 51):
#                                             coicop_code, susenas_code, susenas_item, food_group, food_prep
# Outputs (to 2_process/2_data):
#   fish_book_susenas.csv                     36 rows x 39 columns, the earlier fish book's columns in the same order,
#                                             food_name renamed kkp_fish_name (the KKP fish behind the row, "; " apart)
#   linking_susenas_afcd.csv                  the 17 descriptive columns of the same 36 rows
#   indonesia_fct_aquatic_food.csv            36 rows x 25 columns: coicop_code, susenas_code, susenas_item,
#                                             food_group, then the 21 nutrients named nutrient_unit_100g
#                                             (energy_kcal_100g, protein_g_100g, ..., zinc_mg_100g; the edible
#                                             portion in percent is bdd_pct)
#
# Method, part A (the fish book from the SUSENAS side):
#  - Each aquatic food takes the plain mean, nutrient by nutrient, of the KKP fish linked to it. A fish is
#    identified by its group and name together, because two names (CENDRO, KURISI BALI) occur in two groups.
#    A one-fish aquatic food is that fish's row at full precision.
#  - Every aquatic food has at least one KKP fish; the script stops if one has none.
#  - The preserved aquatic foods (39 to 51) share the fish of their fresh counterparts where the linking
#    workbook says so; food_prep (Raw, Dried; salted, ...) comes from the sheet Food Prep.
#  - habitat and method list the distinct values of the fish behind the row, lower case after the first
#    letter and separated by "; " (Inland; marine), as the earlier fish book writes them. sciname,
#    taxonomic_level and the taxonomy columns list the distinct values the same way.
#  - bdd stays a FRACTION in the fish book, as in the KKP fish book.
#  - All values are used exactly as published; nothing is rounded.
# Method, part B (the aquatic table):
#  - The fish book is read back from disk, so that the table is built from the file as written, and the
#    values read back must equal the object (to 1e-12, the precision of the file's text form).
#  - Every aquatic food is its fish book row at full precision; no row is pooled here.
#  - bdd (edible portion) is a FRACTION in the fish book (0.19-1). TKPI stores it as a PERCENTAGE (0-100),
#    so it is multiplied by 100 here to match and named bdd_pct. This is the only value transformation.
#  - Item 16 "IKAN" is the fish category header: every nutrient blank, bdd included (the same convention
#    as the header rows of the non-aquatic table).
# The script stops on any unexpected condition instead of passing it through.
# If it stops, the intermediate objects stay in the environment for inspection.

# clear workspace
rm(list = ls())
graphics.off()

# libraries
library(tidyverse)
library(readxl)

# files
root          <- "~/Desktop/north_maluku"
kkp_fish_file <- file.path(root, "1_input/2_kkp/fish_book_afcd.csv")
kkp_link_file <- file.path(root, "1_input/2_kkp/linking_susenas_kkp.xlsx")
out_dir       <- file.path(root, "2_process/2_data")
fish_file     <- file.path(out_dir, "fish_book_susenas.csv")
link_out_file <- file.path(out_dir, "linking_susenas_afcd.csv")
stopifnot(dir.exists(out_dir))

# the 21-column panel of the fish books, in their order, and the taxonomy columns
panel <- c("energy", "protein", "fat", "dha_epa", "carbohydrate", "fiber", "ash", "retinol", "beta_carotene",
           "thiamin", "riboflavin", "niacin", "vitamin_c", "calcium", "copper", "iron", "phosphorus",
           "potassium", "sodium", "zinc", "bdd")
taxa  <- c("sciname", "taxonomic_level", "species", "genus", "family", "order", "class", "phylum", "kingdom")

read_fish_book <- function(file) {
  fb <- read_csv(file, col_types = cols(.default = col_character()), na = c("", "NA"),
                 name_repair = "unique_quiet", progress = FALSE)
  names(fb)[1] <- "row_id"
  stopifnot(identical(names(fb)[(which(names(fb) == "kingdom") + 1):ncol(fb)], panel))   # the 21 columns, in order
  fb %>% mutate(across(all_of(panel), as.numeric))
}

###################################################################################################################
## A1. The KKP fish book and the SUSENAS aquatic foods

kkp <- read_fish_book(kkp_fish_file)
stopifnot(nrow(kkp) == 87, !any(duplicated(kkp[c("fish_group", "fish_name")])),
          all(!is.na(kkp[setdiff(panel, "bdd")])))                        # only bdd has gaps

#! warn, replaced edible portion bdd NAs with 1
# 14 KKP fish carry no edible portion. Until they are filled in the KKP fish book, each is treated as fully
# edible (bdd = 1) so that the mean of its aquatic food can be formed. This overstates the edible share
# of every aquatic food that contains one of them; the console names the fish of each affected row.
kkp <- kkp %>% mutate(bdd_missing = is.na(bdd), bdd = ifelse(bdd_missing, 1, bdd))
cat("A1. KKP fish book:", nrow(kkp), "fish;", sum(kkp$bdd_missing), "without bdd, set to 1 (#! warn)\n")

# the 36 aquatic foods as SUSENAS names them: the IKAN header 16 and the foods 17 to 51
ids <- read_xlsx(kkp_link_file, sheet = "Food Prep") %>%
  mutate(across(everything(), as.character), susenas_code = as.numeric(susenas_code)) %>%
  arrange(susenas_code)
stopifnot(identical(names(ids), c("coicop_code", "susenas_code", "susenas_item", "food_group", "food_prep")),
          nrow(ids) == 36, all(ids$susenas_code == 16:51), all(ids$food_group == "IKAN"),
          !any(is.na(ids$susenas_item)))

###################################################################################################################
## A2. The pools: which KKP fish belong to which aquatic food

link <- read_xlsx(kkp_link_file, sheet = "By SUSENAS item") %>%
  transmute(susenas_code = as.numeric(susenas_code), fish_group = kkp_fish_group, fish_name = kkp_fish_name,
            match_status)
key <- function(d) paste(d$fish_group, d$fish_name, sep = " | ")
stopifnot(setequal(link$susenas_code, 17:51), all(link$match_status == "match"),
          !any(is.na(link$fish_name)),                                    # every aquatic food has a KKP fish
          !any(duplicated(link[c("susenas_code", "fish_group", "fish_name")])),
          all(key(link) %in% key(kkp)), all(key(kkp) %in% key(link)))
cat("A2. Pools:", n_distinct(link$susenas_code), "aquatic foods from", nrow(link), "links;",
    sum(table(link$susenas_code) == 1), "aquatic foods with a single fish\n")

###################################################################################################################
## A3. One row per aquatic food: averaged panel, listed descriptors

distinct_values <- function(x) {                                        # the distinct values of a pool, "; " apart
  v <- unique(tolower(unlist(str_split(x[!is.na(x)], ";\\s*"))))
  if (length(v) == 0) return(NA_character_)
  v <- paste(sort(v), collapse = "; ")
  paste0(toupper(substr(v, 1, 1)), substr(v, 2, nchar(v)))               # Inland; marine, as the earlier fish book
}
pooled <- link %>%
  left_join(kkp, by = c("fish_group", "fish_name")) %>%
  group_by(susenas_code) %>%
  summarise(kkp_fish_name = paste(fish_name, collapse = "; "),
            across(c(habitat, method, all_of(taxa)), distinct_values),
            across(all_of(panel), mean),
            n_kkp_fish = n(),
            bdd_note = ifelse(any(bdd_missing), paste("bdd missing, set to 1:", paste(fish_name[bdd_missing], collapse = "; ")), ""),
            .groups = "drop")
stopifnot(nrow(pooled) == 35, all(pooled$susenas_code == 17:51))
cat("A3. Aquatic foods with a fish whose bdd was set to 1:\n")
for (i in which(pooled$bdd_note != "")) cat("  ", pooled$susenas_code[i], pooled$bdd_note[i], "\n")

fish_book_susenas <- ids %>%
  left_join(pooled, by = "susenas_code") %>%
  mutate(row_id = row_number(),
         across(c(kkp_fish_name, habitat, method, all_of(taxa)), ~ replace_na(.x, ""))) %>%
  select(row_id, coicop_code, susenas_code, susenas_item, food_group, kkp_fish_name, habitat, method, food_prep,
         all_of(taxa), all_of(panel), n_kkp_fish)

stopifnot(nrow(fish_book_susenas) == 36, all(fish_book_susenas$susenas_code == 16:51),
          all(is.na(fish_book_susenas[1, panel])),                        # the IKAN header keeps every nutrient blank
          all(!is.na(fish_book_susenas[-1, panel])),
          all(fish_book_susenas$bdd[-1] > 0 & fish_book_susenas$bdd[-1] <= 1))

# hand checks: a one-fish row equals its KKP row; a pooled row equals the mean of its fish
one <- pooled$susenas_code[pooled$n_kkp_fish == 1]
for (cn in panel)
  stopifnot(all(fish_book_susenas[[cn]][match(one, fish_book_susenas$susenas_code)] ==
                kkp[[cn]][match(key(link)[match(one, link$susenas_code)], key(kkp))]))
p18 <- kkp$protein[match(key(link)[link$susenas_code == 18], key(kkp))]
stopifnot(length(p18) > 1, near(fish_book_susenas$protein[fish_book_susenas$susenas_code == 18], mean(p18)))
cat("    checks passed: one-fish rows and pooled means reproduce\n")

###################################################################################################################
## A4. Write the fish book and its linking file

# the file carries the earlier fish book's columns only; n_kkp_fish is printed, not written
print(fish_book_susenas %>% filter(susenas_code != 16) %>%
        transmute(susenas_code, susenas_item = str_trunc(susenas_item, 30), n_kkp_fish,
                  energy = round(energy, 1), protein = round(protein, 2), riboflavin = round(riboflavin, 3), bdd = round(bdd, 3)) %>%
        as.data.frame(), row.names = FALSE)
fish_book_susenas <- fish_book_susenas %>% select(-n_kkp_fish)
out <- fish_book_susenas
names(out)[1] <- ""                                                      # the earlier file's unnamed first column
stopifnot(ncol(out) == 39,                                               # the fish book's columns, in order
          identical(names(out)[-1], c("coicop_code", "susenas_code", "susenas_item", "food_group", "kkp_fish_name",
                                      "habitat", "method", "food_prep", taxa, panel)))
write_csv(out, fish_file, na = "")
cat("A4. Wrote fish_book_susenas.csv  (", nrow(out), " x ", ncol(out), ")\n", sep = "")

# the linking file: the 17 descriptive columns of the same rows, which part B cross-checks against the fish
# book as written before using its values
linking <- fish_book_susenas %>% select(coicop_code, susenas_code, susenas_item, food_group, kkp_fish_name, habitat, method,
                                        food_prep, all_of(taxa))
write_csv(linking, link_out_file, na = "")
cat("    Wrote linking_susenas_afcd.csv  (", nrow(linking), " x ", ncol(linking), ")\n", sep = "")

###################################################################################################################
## B1. Read the fish book back from disk and confirm its structure

# nutrient columns: the fish book's 21 nutrient columns (every column after 'kingdom') in the fish book's order,
# each renamed nutrient_unit_100g: the fish book's name, its unit, per 100 g (bdd, the edible portion in
# percent, becomes bdd_pct). The same names are used in the non-aquatic and complete tables.
id_cols  <- c('coicop_code','susenas_code','susenas_item','food_group')
fish_map <- c(energy='energy_kcal_100g', protein='protein_g_100g', fat='fat_g_100g',
              dha_epa='dha_epa_g_100g', carbohydrate='carbohydrate_g_100g',
              fiber='fiber_g_100g', ash='ash_g_100g', retinol='retinol_mcg_100g',
              beta_carotene='beta_carotene_mcg_100g', thiamin='thiamin_mg_100g',
              riboflavin='riboflavin_mg_100g', niacin='niacin_mg_100g',
              vitamin_c='vitamin_c_mg_100g', calcium='calcium_mg_100g',
              copper='copper_mg_100g', iron='iron_mg_100g',
              phosphorus='phosphorus_mg_100g', potassium='potassium_mg_100g',
              sodium='sodium_mg_100g', zinc='zinc_mg_100g', bdd='bdd_pct')
stopifnot(identical(names(fish_map), panel))

fish <- read_csv(fish_file, col_types = cols(.default = col_character()),
                 name_repair = 'unique_quiet', progress = FALSE)
names(fish)[1] <- 'row_id'                 # the unnamed first column

stopifnot(nrow(fish) == 36, 'kingdom' %in% names(fish),
          all(c(id_cols, 'kkp_fish_name', 'method', 'sciname') %in% names(fish)))
fish_nutr <- names(fish)[(which(names(fish) == 'kingdom') + 1):ncol(fish)]
stopifnot(identical(fish_nutr, names(fish_map)))     # the 21 columns, in the fish book's order
names(fish)[match(names(fish_map), names(fish))] <- unname(fish_map)   # -> nutrient_unit_100g
nutr <- unname(fish_map)
cat('B1. Nutrient columns (from the fish book, renamed):', paste(nutr, collapse = ' '), '\n')

fish <- fish %>%
  mutate(susenas_code = as.numeric(susenas_code),
         across(all_of(nutr), as.numeric))    # every nutrient cell is numeric or blank

# the file as written must give back the object: the text form of the file carries 15 significant digits
for (cn in panel)
  stopifnot(isTRUE(all.equal(fish[[fish_map[[cn]]]], fish_book_susenas[[cn]], tolerance = 1e-12)))
cat('    the fish book read back from disk equals the table written, every nutrient cell (to 1e-12)\n')

header16 <- fish %>% filter(susenas_code == 16)
fish     <- fish %>% filter(susenas_code != 16)
stopifnot(nrow(header16) == 1, header16$susenas_item == 'IKAN',
          all(is.na(header16[nutr])))
stopifnot(nrow(fish) == 35, all(!is.na(fish[nutr])),
          identical(fish$susenas_code, as.numeric(17:51)))   # every aquatic food once, in order
cat('    Fish book: 35 aquatic foods, one row each\n')

###################################################################################################################
## B2. Cross-check against the linking file as written (linking_susenas_afcd.csv)
##     The linking file records which fish stand behind which aquatic food. The fish book carries the same
##     information, so the two files on disk must agree before the fish book's values are used.

lk <- read_csv(link_out_file[1], col_types = cols(.default = col_character()),
               progress = FALSE) %>%
  filter(as.numeric(susenas_code) != 16) %>%
  mutate(susenas_code = as.numeric(susenas_code)) %>%
  arrange(susenas_code)
stopifnot(nrow(lk) == nrow(fish),
          identical(lk$susenas_code, fish$susenas_code),
          identical(lk$kkp_fish_name, fish$kkp_fish_name),
          identical(lk$method,       fish$method),
          identical(lk$sciname,      fish$sciname))
cat('B2. Linking file and fish book agree on code, name, method, sciname\n')

###################################################################################################################
## B3. bdd_pct: fraction -> percentage (the only transformation)

stopifnot(all(fish$bdd_pct > 0 & fish$bdd_pct <= 1))     # confirms the fraction basis
fish <- fish %>% mutate(bdd_pct = bdd_pct * 100)
cat('B3. bdd_pct converted from fraction to percentage: range',
    round(min(fish$bdd_pct), 2), '-', round(max(fish$bdd_pct), 2), '%\n')

###################################################################################################################
## B4. Assemble - header row 16 + one row per aquatic food, 4 id columns + 21 nutrients

fct_aquatic <- bind_rows(header16, fish) %>%
  arrange(susenas_code) %>%                             # the IKAN header keeps every nutrient blank
  select(all_of(id_cols), all_of(nutr))

stopifnot(nrow(fct_aquatic) == 36, ncol(fct_aquatic) == 4 + length(nutr),
          all(fct_aquatic$susenas_code == 16:51),
          all(is.na(fct_aquatic[fct_aquatic$susenas_code == 16, nutr])),
          all(!is.na(fct_aquatic[fct_aquatic$susenas_code != 16, nutr])))

# every aquatic food must equal its fish book row exactly in every nutrient
for (cn in nutr)
  stopifnot(all(fct_aquatic[[cn]][match(17:51, fct_aquatic$susenas_code)] ==
                fish[[cn]][match(17:51, fish$susenas_code)]))

###################################################################################################################
## B5. Write, and keep the two tables in the environment

write_csv(fct_aquatic, file.path(out_dir, 'indonesia_fct_aquatic_food.csv'), na = '')
cat('B5. Wrote indonesia_fct_aquatic_food.csv  (', nrow(fct_aquatic), ' x ', ncol(fct_aquatic), ')\n', sep = '')

rm(list = setdiff(ls(), c('fish_book_susenas', 'fct_aquatic')))
