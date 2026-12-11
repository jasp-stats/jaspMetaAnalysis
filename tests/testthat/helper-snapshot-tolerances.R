snapshotPlatform <- Sys.info()[["sysname"]]
if (snapshotPlatform == "Linux" && file.exists("/etc/os-release") &&
    any(grepl("^ID=(ubuntu|\"ubuntu\"|'ubuntu')$", readLines("/etc/os-release", warn = FALSE))))
  snapshotPlatform <- "Ubuntu"

# Apply the absolute tolerance only to the named columns on the affected runners.
platformSnapshotColumns <- function(platforms, fields, columns = list(), atol = 1e-6) {
  if (snapshotPlatform %in% platforms)
    for (field in fields)
      columns[[field]] <- c(columns[[field]], atol = atol)
  columns
}
