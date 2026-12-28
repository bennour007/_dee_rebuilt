# Read the workbook, rebuild the index from the 90 sub-indicators, compare with the published cells.
source("R/00_structure.R"); source("R/01_engine.R"); library(readxl)
wb <- "../RAW_DATA/DEE_2017_2024_V4_11_07_2026.xlsm"
num <- function(r) as.matrix(suppressWarnings(read_excel(wb, "database", r, col_names = FALSE,
         col_types = "numeric", na = c("", "..", "NA", "#NV"), .name_repair = "minimal")))
meta <- as.data.frame(read_excel(wb, "database", "A8:I1391", col_names = FALSE, .name_repair = "minimal"))[, 2:8]
names(meta) <- c("iso","country","year","pop","gdp","region","income")
meta$year <- as.integer(meta$year); meta$gdp <- as.numeric(meta$gdp); meta$pop <- as.numeric(meta$pop)
sub_names <- unlist(read_excel(wb, "database", "K6:CV6", col_names = FALSE, .name_repair = "minimal"))
sub <- num("K8:CV1391")
ind <- make_indicators(sub); v <- make_variables(ind); p <- make_pillars(v); h <- penalise(p); d <- index(h)
pub <- list(indicators = num("IX8:LI1391"), variables = num("NP8:OM1391"), pillars = num("PO8:PZ1391"),
            penalised = num("QB8:QM1391"), dee = num("QR8:QR1391"))
ours <- list(indicators = ind, variables = v, pillars = p, penalised = h, dee = cbind(d))
audit <- do.call(rbind, lapply(names(pub), function(k) data.frame(step = k, cells = sum(!is.na(pub[[k]])),
  largest_gap = max(abs(ours[[k]] - pub[[k]]), na.rm = TRUE),
  blanks_differ = sum(is.na(ours[[k]]) != is.na(pub[[k]])))))
print(audit); print(head(meta))
saveRDS(list(meta = meta, sub = sub, sub_names = sub_names, ind = ind, v = v, p = p, h = h, dee = d, audit = audit),
        "outputs/base.rds")
