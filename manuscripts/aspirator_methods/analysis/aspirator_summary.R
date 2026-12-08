# Summary values, trends, and figures for the aspirator methods manuscript.
#
# Usage (from the aspirator_methods folder):
#   Rscript analysis/aspirator_summary.R [data_dir] [output_dir]
# Defaults: data_dir = "data_templates", output_dir = "outputs".
#
# Inputs (see data_templates/README.md): collections.csv, specimens.csv,
#   bill_of_materials.csv, comparators.csv
# Outputs: table1_bom.csv, table3_summary.csv, cost_summary.csv,
#   reliability.csv, glmm_setting_season.csv, fig2_species.png,
#   fig3_trends.png

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(tidyr); library(ggplot2)
  library(glmmTMB); library(mgcv)
})

args <- commandArgs(trailingOnly = TRUE)
data_dir <- if (length(args) >= 1) args[1] else "data_templates"
out_dir  <- if (length(args) >= 2) args[2] else "outputs"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

setting_levels <- c("Costa Rica", "Puerto Rico", "Colombia", "Las Vegas")

coll <- read_csv(file.path(data_dir, "collections.csv"), show_col_types = FALSE) |>
  mutate(date = as.Date(date),
         setting = factor(setting, levels = setting_levels),
         person_min = n_collectors * minutes)
spec <- read_csv(file.path(data_dir, "specimens.csv"), show_col_types = FALSE) |>
  mutate(taxon = trimws(paste(genus, species)))
bom  <- read_csv(file.path(data_dir, "bill_of_materials.csv"), show_col_types = FALSE)
comp <- read_csv(file.path(data_dir, "comparators.csv"), show_col_types = FALSE)

if (nrow(coll) == 0) stop("collections.csv has no rows: fill in the template first.")
if (anyDuplicated(coll$collection_id)) stop("Duplicate collection_id values in collections.csv.")
if (!all(spec$collection_id %in% coll$collection_id)) stop("specimens.csv has collection_id values not in collections.csv.")
if (any(is.na(coll$setting))) stop("Unrecognized setting name; use: ", paste(setting_levels, collapse = ", "))

is_aeg <- function(d) d$genus == "Aedes" & d$species == "aegypti"

# ---- Per-collection Ae. aegypti counts (zeros kept) ----
aeg <- spec |> filter(is_aeg(spec)) |>
  group_by(collection_id) |>
  summarise(aeg_total = sum(count),
            aeg_f = sum(count[sex == "F"]),
            aeg_bf = sum(count[sex == "F" & abdominal_status == "blood-fed"]),
            aeg_grav = sum(count[sex == "F" & abdominal_status %in% c("gravid", "half-gravid")]),
            aeg_f_scored = sum(count[sex == "F" & !is.na(abdominal_status) & abdominal_status != "unscored"]),
            .groups = "drop")
all_spp <- spec |> group_by(collection_id) |>
  summarise(all_total = sum(count),
            identifiable = sum(count[identifiable_to_species %in% c(TRUE, "TRUE")]),
            .groups = "drop")

cc <- coll |>
  left_join(aeg, by = "collection_id") |>
  left_join(all_spp, by = "collection_id") |>
  mutate(across(c(aeg_total, aeg_f, aeg_bf, aeg_grav, aeg_f_scored, all_total, identifiable),
                ~ replace_na(.x, 0)),
         cpue = aeg_total / person_min)

# ---- Table 1: bill of materials ----
bom <- bom |> mutate(line_cost_usd = quantity * unit_cost_usd)
unit_cost <- sum(bom$line_cost_usd)
write_csv(bind_rows(bom, tibble(component = "TOTAL per unit", line_cost_usd = unit_cost)),
          file.path(out_dir, "table1_bom.csv"))

# ---- Table 3: summary by setting and overall ----
pct <- function(x, n) ifelse(n > 0, 100 * x / n, NA_real_)
summarise_block <- function(d) {
  d |> summarise(
    collections = n(),
    sites = n_distinct(site_id),
    person_hours = sum(person_min) / 60,
    total_mosquitoes = sum(all_total),
    aeg_n = sum(aeg_total),
    aeg_pct_of_catch = pct(sum(aeg_total), sum(all_total)),
    # site positivity: site positive if Ae. aegypti found on any visit
    site_positivity_pct = 100 * mean(tapply(aeg_total, site_id, sum) > 0),
    collection_positivity_pct = 100 * mean(aeg_total > 0),
    aeg_per_collection_mean = mean(aeg_total),
    aeg_per_collection_sd = sd(aeg_total),
    aeg_per_collection_median = median(aeg_total),
    cpue_mean = mean(cpue),
    cpue_sd = sd(cpue),
    pooled_cpue = sum(aeg_total) / sum(person_min),
    female_pct = pct(sum(aeg_f), sum(aeg_total)),
    bloodfed_pct_of_scored_females = pct(sum(aeg_bf), sum(aeg_f_scored)),
    gravid_pct_of_scored_females = pct(sum(aeg_grav), sum(aeg_f_scored)),
    identifiable_pct = pct(sum(identifiable), sum(all_total)),
    devices_used = n_distinct(device_id),
    .groups = "drop")
}
tab3 <- bind_rows(
  cc |> group_by(setting) |> summarise_block() |> mutate(setting = as.character(setting)),
  cc |> summarise_block() |> mutate(setting = "Overall"))

# cost per mosquito: material cost of the units used in a setting / mosquitoes they caught
tab3 <- tab3 |> mutate(material_cost_usd = devices_used * unit_cost,
                       cost_per_mosquito_usd = material_cost_usd / total_mosquitoes)
write_csv(tab3, file.path(out_dir, "table3_summary.csv"))

# ---- Cost comparison ----
cost <- comp |> mutate(diy_unit_cost_usd = unit_cost,
                       pct_savings = 100 * (1 - unit_cost / price_usd),
                       diy_units_per_commercial = price_usd / unit_cost)
write_csv(cost, file.path(out_dir, "cost_summary.csv"))

# ---- Reliability ----
rel <- coll |> summarise(operating_hours = sum(minutes) / 60,
                         failures = sum(device_failures, na.rm = TRUE),
                         failures_per_100h = 100 * failures / operating_hours,
                         repaired_in_field = sum(repaired_in_field %in% c(TRUE, "TRUE")))
write_csv(rel, file.path(out_dir, "reliability.csv"))

# ---- GLMM: Ae. aegypti counts ~ setting + season, offset effort, random site ----
# Season defaults to calendar month; replace with wet/dry season per setting if preferred.
cc <- cc |> mutate(month = factor(format(date, "%m")))
fit_glmm <- function(formula) {
  tryCatch(glmmTMB(formula, family = nbinom2, data = cc), error = function(e) NULL)
}
m <- fit_glmm(aeg_total ~ setting + month + offset(log(person_min)) + (1 | site_id))
if (is.null(m)) m <- fit_glmm(aeg_total ~ setting + offset(log(person_min)) + (1 | site_id))
if (!is.null(m)) {
  co <- summary(m)$coefficients$cond
  rr <- data.frame(term = rownames(co),
                   rate_ratio = exp(co[, "Estimate"]),
                   lower95 = exp(co[, "Estimate"] - 1.96 * co[, "Std. Error"]),
                   upper95 = exp(co[, "Estimate"] + 1.96 * co[, "Std. Error"]),
                   p = co[, "Pr(>|z|)"], row.names = NULL)
  write_csv(rr, file.path(out_dir, "glmm_setting_season.csv"))
} else {
  warning("GLMM did not converge; check data (too few collections or no Ae. aegypti?).")
}

# ---- Figure 2: species composition by setting ----
comp_df <- spec |> left_join(select(coll, collection_id, setting), by = "collection_id") |>
  mutate(taxon = ifelse(identifiable_to_species %in% c(TRUE, "TRUE"), taxon, "Unidentified")) |>
  group_by(setting, taxon) |> summarise(n = sum(count), .groups = "drop") |>
  group_by(setting) |> mutate(prop = n / sum(n)) |> ungroup()
top_taxa <- comp_df |> group_by(taxon) |> summarise(n = sum(n)) |> arrange(desc(n)) |>
  slice_head(n = 6) |> pull(taxon)
comp_df <- comp_df |> mutate(taxon = ifelse(taxon %in% top_taxa, taxon, "Other")) |>
  group_by(setting, taxon) |> summarise(prop = sum(prop), n = sum(n), .groups = "drop")
totals <- comp_df |> group_by(setting) |> summarise(n = sum(n))

p2 <- ggplot(comp_df, aes(setting, prop, fill = taxon)) +
  geom_col(width = 0.7) +
  geom_text(data = totals, aes(setting, 1.03, label = paste0("n = ", n)),
            inherit.aes = FALSE, size = 3.2) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1.06)) +
  scale_fill_brewer(palette = "Set2", name = NULL) +
  labs(x = NULL, y = "Proportion of catch") +
  theme_classic(base_size = 11) +
  theme(legend.text = element_text(face = "italic"))
ggsave(file.path(out_dir, "fig2_species.png"), p2, width = 6.5, height = 4, dpi = 300)
ggsave(file.path(out_dir, "fig2_species.pdf"), p2, width = 6.5, height = 4)  # editable in Illustrator

# ---- Figure 3: CPUE trends by setting ----
p3 <- ggplot(cc, aes(date, cpue)) +
  geom_point(alpha = 0.35, size = 1) +
  geom_smooth(method = "gam", formula = y ~ s(x, k = 5), colour = "black", linewidth = 0.7) +
  facet_wrap(~ setting, scales = "free_x") +
  labs(x = NULL, y = expression(italic("Ae. aegypti") ~ "per person-minute")) +
  theme_classic(base_size = 11)
ggsave(file.path(out_dir, "fig3_trends.png"), p3, width = 7, height = 5, dpi = 300)
ggsave(file.path(out_dir, "fig3_trends.pdf"), p3, width = 7, height = 5)

message("Unit cost (US$): ", round(unit_cost, 2))
message("Outputs written to ", normalizePath(out_dir))
