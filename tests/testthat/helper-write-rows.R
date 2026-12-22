# Frames for the writers' tests, and a write of summary, churn and API rows through
# upsert_versions, replacing the stored rows of the (package, version) pairs given.

.empty_churn <- function() {
  data.frame(package = character(0), version = character(0),
             file = character(0), added = integer(0), deleted = integer(0),
             stringsAsFactors = FALSE)
}

.empty_api <- function() {
  data.frame(package = character(0), version = character(0),
             exports_added = character(0), exports_removed = character(0),
             n_exports = integer(0), stringsAsFactors = FALSE)
}

.write_rows <- function(con, summary_df, churn_df, api_df, analyzer_version = NA_character_) {
  upsert_versions(con, summary_df, churn_df, api_df, NULL, NULL,
                  keys = summary_df[, c("package", "version")],
                  analyzer_version = analyzer_version)
}
