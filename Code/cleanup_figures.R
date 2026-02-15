# cleanup_figures.R - Keep only latest figure per base name
# Run from project root. Removes older timestamped duplicates.

fig_dir <- "Figures"
figs <- list.files(fig_dir, pattern = "\\.png$", full.names = TRUE)
bases <- sub("_\\d{8}_\\d{6}\\.png$", "", basename(figs))
bases <- sub("\\.png$", "", bases)
info <- file.info(figs)
to_keep <- character(0)
to_remove <- character(0)
for (b in unique(bases)) {
  idx <- which(bases == b)
  if (length(idx) == 1) {
    to_keep <- c(to_keep, figs[idx])
  } else {
    ord <- order(info$mtime[idx], decreasing = TRUE)
    to_keep <- c(to_keep, figs[idx[ord[1]]])
    to_remove <- c(to_remove, figs[idx[ord[-1]]])
  }
}
message("Keeping ", length(to_keep), " figures")
message("Removing ", length(to_remove), " older duplicates")
invisible(file.remove(to_remove))
message("Done")
