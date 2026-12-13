ink <- "#2F7F7B"

lab_theme <- function() {
  theme_minimal(base_size = 15) +
    theme(text = element_text(colour = ink), axis.text = element_text(colour = ink),
          panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
          panel.grid.major.y = element_line(colour = "#D9E7E5"),
          plot.background = element_rect(fill = "white", colour = NA),
          plot.title = element_text(face = "bold"), plot.caption = element_text(hjust = 0),
          plot.margin = margin(6, 20, 6, 5), legend.position = "bottom", legend.title = element_blank())
}

trend_plot <- function(d, limit, size, single, compact = FALSE) {
  groups <- c("Within rules", "Investigate")
  d$group <- factor(ifelse(d$flag, groups[2], groups[1]), levels = groups)
  p <- ggplot(d, aes(date, value)) +
    geom_hline(yintercept = limit, linetype = "dotted", colour = ink) +
    geom_hline(yintercept = single, linetype = "dashed", colour = ink)
  if (nrow(d) > 1L) p <- p + geom_line(colour = "#638985", linewidth = 0.6)
  p <- p + geom_point(aes(shape = group, colour = group), size = 3.5, show.legend = TRUE) +
    scale_colour_manual(values = c("#146441", "#A32639"), drop = FALSE) +
    scale_shape_manual(values = c(16, 17), drop = FALSE) +
    scale_x_date(breaks = scales::breaks_pretty(if (compact) 3 else 6),
                 labels = function(x) format(x, "%d %b\n%Y")) +
    expand_limits(y = 0) +
    labs(x = NULL, y = "Residue (micrograms/part)",
         caption = sprintf("Dotted: %s in a row > %s\nDashed: single > %s", size, limit, single)) +
    lab_theme()
  out <- d[d$excluded, , drop = FALSE]
  if (nrow(out)) p <- p + geom_point(data = out, shape = 4, size = 6, stroke = 1.4, colour = ink)
  p
}

density_plot <- function(x) {
  ggplot(data.frame(value = x), aes(value)) +
    geom_density(bounds = c(0, Inf), fill = "#D8EEEB", colour = ink, linewidth = 1.1) +
    geom_rug(sides = "b", colour = ink) +
    scale_x_continuous(limits = c(0, NA)) +
    labs(x = "Positive residue\n(micrograms/part)", y = "Density") + lab_theme()
}

