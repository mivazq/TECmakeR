# Equivalence: user's original breakdowns.R vs TECmakeR on synthetic 2025 data
suppressMessages({library(dplyr); library(tidyr)})
up <- "/mnt/user-data/uploads"
f <- function(p) list.files(up, pattern = p, full.names = TRUE)[1]
set.seed(42)
setup <- tec_setup(f("Matrix.*xlsx$"), 2025, "CH")

# ---- synthetic base table
grp <- nace_groups("2.1")
grp <- grp[substr(grp, 1, 1) %in% LETTERS[1:22]]
cp  <- setup$codes$COUNTERPART_AREA
countries <- c("DE","FR","IT","US","CN","AT","ES","NL","PL","JP","BR","IN","ZZ","RU","GB","NO","CA","AU","D09")
geo_of <- function(x) ifelse(x %in% c("DE","FR","IT","AT","ES","NL","PL"), "F4", ifelse(x %in% c("US","CA"), "A5", ifelse(x %in% c("CN","JP","IN"), "S3", "O2")))
eco_of <- function(x) ifelse(x %in% c("DE","FR","IT","AT","ES","NL","PL"), "B00", "D0")
n_ent <- 400
ent <- data.frame(entid = as.character(1000 + 1:n_ent),
  ACTIVITY_3D = sample(c(grp, "_U"), n_ent, TRUE, prob = c(rep(1, length(grp)), 30)),
  NUMBER_EMPL = sample(c("ELT10","E10T49","E50T249","EGE250","_U"), n_ent, TRUE),
  TYPE_CONTROL = sample(c("DI","DM","F","_U"), n_ent, TRUE),
  EXPORTS_INTENSITY = sample(c("PC0","PC0T24","PC25T49","PC50T74","PC_GE75","_U"), n_ent, TRUE),
  TYPE_TRADER = sample(c("TWT","OWT"), n_ent, TRUE),
  NUMBER_PARTNERS = sample(c("P1","P2","P3T5","P6T9","PGE20"), n_ent, TRUE), stringsAsFactors = FALSE)
ent$TRADE_POPULATION <- "BR"
rows <- ent[sample(n_ent, 3000, TRUE), ]
rows$FLOW <- sample(c("M","X"), 3000, TRUE)
rows$country_isoalpha2 <- sample(countries, 3000, TRUE)
rows$geo_area <- geo_of(rows$country_isoalpha2); rows$eco_area <- eco_of(rows$country_isoalpha2)
rows$PRODUCT <- sample(setup$codes$PRODUCT$code[setup$codes$PRODUCT$B10 & setup$codes$PRODUCT$code != "_T"], 3000, TRUE)
rows$CHF_VALUE <- round(runif(3000, 1, 1e5))
# some PI / NRT / NCL
extra <- rows[1:200, ]; extra$entid <- paste0("PI_", 1:200 %% 7); extra$TRADE_POPULATION <- sample(c("PI","NRT","NCL"), 200, TRUE)
extra$NUMBER_EMPL <- extra$ACTIVITY_3D <- extra$TYPE_CONTROL <- "_U"; extra$ACTIVITY_3D <- "_U"
rows <- bind_rows(rows, extra)
rows$is_BRM <- rows$TRADE_POPULATION %in% c("NCL","BR") & (rows$ACTIVITY_3D == "_U" | rows$NUMBER_EMPL == "_U" | rows$TYPE_CONTROL == "_U")
rows$TYPE_TRADER[rows$TRADE_POPULATION != "BR"] <- "_U"
base_all <- rows

# ---- new
new <- build_breakdowns(base_all, setup)

# ---- old (user's code, minus I/O)
SETTINGS <- list(); src <- readLines(f("settings.R"))
eval(parse(text = src), envir = environment())   # defines SETTINGS (YYYY = 2025)
stopifnot(SETTINGS$YYYY == 2025)
old_src <- readLines(f("breakdowns.R"))
old_src <- old_src[-(1:2)]                         # drop base_table() call
old_src <- old_src[!grepl("^save\\(", old_src)]
cut <- grep("^# Generate PLZ-counts table", old_src)
old_src <- old_src[seq_len(cut - 1)]
old_env <- environment(); eval(parse(text = old_src))

cmp <- function(id) {
  a <- get(paste0("B", id)); b <- new[[paste0("B", id)]]
  key <- intersect(names(a), names(b)); key <- setdiff(key, c("OBS_VALUE"))
  a <- a |> mutate(across(everything(), as.character)); b <- b |> mutate(across(everything(), as.character))
  a$OBS_VALUE <- as.numeric(a$OBS_VALUE); b$OBS_VALUE <- as.numeric(b$OBS_VALUE)
  a <- a[do.call(order, a[c(key)]), ]; b <- b[do.call(order, b[c(key)]), ]
  same <- nrow(a) == nrow(b) && isTRUE(all.equal(as.data.frame(a), as.data.frame(b), check.attributes = FALSE))
  if (!same) {
    only_old <- anti_join(a, b, by = key); only_new <- anti_join(b, a, by = key)
    cat(sprintf("B%-2d DIFF rows old=%d new=%d only_old=%d only_new=%d\n", id, nrow(a), nrow(b), nrow(only_old), nrow(only_new)))
    print(head(only_old, 3)); print(head(only_new, 3))
  } else cat(sprintf("B%-2d identical (%d rows)\n", id, nrow(a)))
}
for (i in 1:10) cmp(i)
# B11: old (before PLZ merge) -> apply same TRDR/filter step as in the user's script
b11o <- B11
b11o <- bind_rows(b11o, b11o |> filter(INDICATOR == "ENT") |> mutate(INDICATOR = "TRDR")) |>
  filter((TRADE_POPULATION == "_T" & INDICATOR %in% "STAT_VAL") | (TRADE_POPULATION == "BR" & INDICATOR %in% c("STAT_VAL","TRDR","ENT")) |
         (TRADE_POPULATION == "NRT" & INDICATOR %in% c("STAT_VAL","TRDR")) | (TRADE_POPULATION == "PI" & INDICATOR %in% c("STAT_VAL","TRDR")) |
         (TRADE_POPULATION == "NCL" & INDICATOR %in% c("STAT_VAL","TRDR","ENT")) | (TRADE_POPULATION == "BRM" & INDICATOR %in% c("STAT_VAL","ENT")))
B11 <- b11o; cmp(11)
