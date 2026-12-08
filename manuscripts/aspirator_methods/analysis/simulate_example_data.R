# Writes SIMULATED data in the template format, only to test aspirator_summary.R.
# These numbers are invented and must never be reported.
# Usage: Rscript analysis/simulate_example_data.R [output_dir]
set.seed(42)
out <- if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else "example_data_SIMULATED"
dir.create(out, showWarnings = FALSE, recursive = TRUE)

settings <- c("Costa Rica", "Puerto Rico", "Colombia", "Las Vegas")
codes <- c("CR", "PR", "CO", "LV")
mu <- c(4, 3, 5, 0.6)  # invented mean Ae. aegypti per collection
coll <- do.call(rbind, lapply(seq_along(settings), function(i) {
  n_sites <- 30
  visits <- expand.grid(site = 1:n_sites, visit = 1:4)
  data.frame(
    collection_id = sprintf("%s-%04d", codes[i], seq_len(nrow(visits))),
    setting = settings[i],
    site_id = sprintf("%s-H%02d", codes[i], visits$site),
    date = as.Date("2024-03-01") + visits$visit * 45 + sample(0:10, nrow(visits), TRUE),
    latitude = NA, longitude = NA, location = "indoor",
    n_collectors = sample(1:2, nrow(visits), TRUE), minutes = 15,
    device_id = paste0("U", sample(1:4, nrow(visits), TRUE)),
    device_failures = rbinom(nrow(visits), 1, 0.02),
    failure_type = "", repaired_in_field = "", notes = "SIMULATED")
}))
coll$failure_type[coll$device_failures > 0] <- "battery"
coll$repaired_in_field[coll$device_failures > 0] <- "TRUE"

rows <- list()
for (k in seq_len(nrow(coll))) {
  i <- match(coll$setting[k], settings)
  n_aeg <- rnbinom(1, size = 0.8, mu = mu[i] * coll$n_collectors[k])
  n_cx <- rnbinom(1, size = 0.8, mu = 2)
  if (n_aeg > 0) {
    f <- rbinom(1, n_aeg, 0.6); bf <- rbinom(1, f, 0.4)
    rows[[length(rows) + 1]] <- data.frame(
      collection_id = coll$collection_id[k], genus = "Aedes", species = "aegypti",
      sex = c("F", "F", "M"), abdominal_status = c("blood-fed", "unfed", ""),
      identifiable_to_species = TRUE, count = c(bf, f - bf, n_aeg - f))
  }
  if (n_cx > 0) rows[[length(rows) + 1]] <- data.frame(
    collection_id = coll$collection_id[k], genus = "Culex", species = "quinquefasciatus",
    sex = "F", abdominal_status = "unscored", identifiable_to_species = TRUE, count = n_cx)
}
spec <- do.call(rbind, rows); spec <- spec[spec$count > 0, ]

bom <- data.frame(component = c("Body tube", "Collection cup", "Mesh", "Fan", "Battery", "Wiring/switch"),
                  specification = "SIMULATED", source = "SIMULATED", quantity = c(1, 4, 1, 1, 1, 1),
                  unit_cost_usd = c(4, 0.5, 1, 12, 15, 5), purchase_country = "", purchase_date = "")
comp <- data.frame(model = "Commercial aspirator (SIMULATED price)", vendor = "",
                   includes_battery_charger = TRUE, price_usd = 300, date_accessed = "")

write.csv(coll, file.path(out, "collections.csv"), row.names = FALSE)
write.csv(spec, file.path(out, "specimens.csv"), row.names = FALSE)
write.csv(bom, file.path(out, "bill_of_materials.csv"), row.names = FALSE)
write.csv(comp, file.path(out, "comparators.csv"), row.names = FALSE)
message("Simulated test data written to ", out)
