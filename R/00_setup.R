#Shared settings for every figure in the report, loaded at the top of scripts 02-04
#Grey = still in business / reference, red = bankrupt / risk, one highlight colour if a
#third group needs to stand out

col_running   <- "grey70"    # firms still in business, reference values
col_dark      <- "grey40"    # second grey when two neutral groups are shown
col_bankrupt  <- "red"       # bankrupt firms and the risk signal
col_highlight <- "#1F5A96"   # highlight colour, only used when grey and red are not enough

#All report figures are saved in this folder
fig_dir <- "figures"
dir.create(fig_dir, showWarnings = FALSE)

#Base R plots are drawn twice: once on screen and once into the png file
save_base_plot <- function(file, width, height, draw) {
  draw()
  png(file.path(fig_dir, file), width = width, height = height, units = "in", res = 300)
  draw()
  dev.off()
}

#ggplot figures are saved with a white background
save_gg_plot <- function(file, plot, width, height) {
  print(plot)
  ggplot2::ggsave(file.path(fig_dir, file), plot, width = width, height = height,
                  dpi = 300, bg = "white")
}
