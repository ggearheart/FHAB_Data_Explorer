# Refresh the bundled fallback snapshot from both live sources.
# Run from the project root:  Rscript scripts/refresh_snapshot.R
source(file.path("R", "data.R"))
path <- write_snapshot()
s <- readRDS(path)
cat(sprintf("Wrote %s (%.0f KB)\n  portal as of %s: %d reports, %d cases, %d responses\n  lab as of %s: %d results\n",
            path, file.size(path) / 1024, s$portal$as_of, nrow(s$portal$reports),
            nrow(s$portal$cases), nrow(s$portal$responses), s$lab$as_of, nrow(s$lab$lab)))
