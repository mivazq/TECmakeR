# NACE structure (official lists, Eurostat RAMON / EU Vocabularies) ----------
# Built by data-raw/build_sysdata.R; stored in R/sysdata.rda as `nace_structure`
# (columns: revision, section, division, group).

# All group codes (section letter + 3 digits) of a NACE revision
.nace_groups <- function(revision = "2.1") {
  ref <- nace_structure[nace_structure$revision == as.character(revision) &
                        nace_structure$group != "", ]
  paste0(ref$section, ref$group)
}
