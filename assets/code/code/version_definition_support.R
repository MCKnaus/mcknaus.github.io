# Follow-up training status -----------------------------------------------------

read_training_status = function(project_dir, applicant_ids) {
  raw = haven::read_sas(file.path(project_dir, "raw_data", "impact.sas7bdat"),
                        col_select = c("MPRID", "EVERJCV"))
  index = match(applicant_ids, raw$MPRID)
  # Return one follow-up response per applicant, in Notebook 1's estimation order.
  stopifnot(!anyNA(applicant_ids), !anyDuplicated(applicant_ids),
            !anyDuplicated(raw$MPRID), !anyNA(index))
  raw$EVERJCV[index]
}

# Treatment-version flow -------------------------------------------------------

plot_version_flow = function(versions) {
  # Each disaggregated version has one path. The factor order places trades
  # belonging to Craft or Service next to one another on all three axes.
  paths = versions %>%
    count(Aggregated, Original, Disaggregated, name = "n") %>%
    arrange(Aggregated, Original, Disaggregated) %>%
    mutate(height = 2.4 * n / max(n), top = .65 + height - cumsum(.65 + height))

  node_positions = function(groups) {
    paths %>% group_by(node = groups) %>%
      mutate(mid = (max(top) + min(top - height)) / 2,
             upper = mid + sum(height) / 2 + height - cumsum(height),
             lower = upper - height, total = sum(n)) %>% ungroup()
  }
  ports = lapply(paths[names(versions)], node_positions)

  # Interpolate the upper and lower edges of each band between adjacent axes.
  ribbons = function(left, right, x0, x1, fill_group) {
    expand_grid(path = seq_len(nrow(paths)), u = seq(0, 1, length.out = 61)) %>%
      mutate(s = u^2 * (3 - 2 * u), x = x0 + u * (x1 - x0),
             upper = (1 - s) * left$upper[path] + s * right$upper[path],
             lower = (1 - s) * left$lower[path] + s * right$lower[path],
             colour_group = fill_group[path])
  }
  aggregate_group = as.character(paths$Aggregated)
  residual = paths$Original == "JC w/o voc"
  detailed_group = if_else(residual, paths$Disaggregated, aggregate_group)
  bands = bind_rows(
    ribbons(ports$Aggregated, ports$Original, 0, .83, aggregate_group),
    ribbons(ports$Original, ports$Disaggregated, 1.53, 2.36, detailed_group),
    .id = "span"
  )
  nodes = bind_rows(ports, .id = "axis") %>%
    distinct(axis, node, mid, total) %>%
    mutate(x = c(Aggregated = -.035, Original = 1.18, Disaggregated = 2.395)[axis],
           just = c(Aggregated = 1, Original = .5, Disaggregated = 0)[axis],
           label = paste0(node, " (", scales::comma(total), ")"))

  aggregate_names = sort(levels(versions$Aggregated))
  status_names = paths$Disaggregated[residual]
  colours = c(setNames(viridisLite::viridis(length(aggregate_names), end = .9), aggregate_names),
              setNames(viridisLite::viridis(length(status_names), begin = .075, end = .775), status_names))

  ggplot(bands, aes(x = x, group = interaction(span, path))) +
    geom_ribbon(aes(ymin = lower, ymax = upper, fill = colour_group), alpha = .75) +
    geom_text(data = nodes, aes(x = x, y = mid, hjust = just, label = label),
              inherit.aes = FALSE, size = 3.3) +
    annotate("text", x = c(-.035, 1.18, 2.395), y = .8, hjust = c(1, .5, 0),
             label = c("Aggregated (7)", "Original (12)", "Disaggregated (14)"),
             fontface = "bold", size = 3.9) +
    scale_fill_manual(values = colours, guide = "none") +
    coord_cartesian(xlim = c(-.64, 3.82), expand = FALSE, clip = "off") +
    theme_void() + theme(plot.margin = margin(12, 10, 10, 10))
}

# Component estimates and paired-difference figures ---------------------------

plot_components = function(data, critical, component_labels, axis_title, upper = 4.55) {
  series = c(Original = "Main", Aggregated = "Aggregated", Disaggregated = "Disaggregated")
  colours = setNames(viridisLite::viridis(3, end = .9), c("Original", "Disaggregated", "Aggregated"))
  shapes = c(Original = 16, Aggregated = 17, Disaggregated = 15)
  data = data %>%
    mutate(position = match(component, rev(component_labels)),
           specification = factor(specification, levels = names(series)))
  dodge = position_dodge(width = .5, orientation = "y", reverse = TRUE)

  ggplot(data, aes(x = estimate, y = position, colour = specification, shape = specification)) +
    geom_vline(xintercept = 0, colour = "grey70") +
    geom_errorbar(aes(xmin = estimate - critical * se, xmax = estimate + critical * se),
                  orientation = "y", position = dodge, width = .15) +
    geom_point(position = dodge, size = 2.5) +
    scale_y_continuous(breaks = 4:1, minor_breaks = NULL,
                       labels = expression(Delta[1], Delta[2], Delta[3], Delta[4])) +
    scale_colour_manual(values = colours, labels = series) +
    scale_shape_manual(values = shapes, labels = series) +
    coord_cartesian(ylim = c(.45, upper), expand = c(top = FALSE, bottom = FALSE)) +
    labs(x = axis_title, y = NULL, colour = NULL, shape = NULL) +
    theme_minimal() + theme(legend.position = "bottom")
}

plot_version_differences = function(comparison, critical, component_labels) {
  differences = comparison %>% transmute(specification, component, estimate = difference, se)
  tests = distinct(comparison, specification, joint_p)
  labels = paste(tests$specification, "p", format_test_p(tests$joint_p))
  box = paste("Joint Wald tests (3 df)", paste(labels, collapse = "       "), sep = "\n")
  center = with(differences, mean(range(estimate - critical * se, estimate + critical * se)))
  plot_components(differences, critical, component_labels,
                  "Alternative minus main (1995 dollars per week)", upper = 5.30) +
    annotate("label", x = center, y = 4.91, label = box, size = 3.6,
             lineheight = 1.15, linewidth = .3, label.padding = grid::unit(.25, "lines"),
             fill = "white", colour = "black")
}

save_version_plot = function(plot, directory, name, width, height) {
  ggsave(file.path(directory, paste0(name, ".png")), plot, width = width, height = height,
         dpi = 600, bg = "white")
  ggsave(file.path(directory, paste0(name, ".pdf")), plot, width = width, height = height,
         device = cairo_pdf)
}

format_test_p = function(p) {
  ifelse(p < .001, "< .001", paste0("= ", sub("^0", "", sprintf("%.3f", p))))
}

format_dollars = function(value) {
  paste0(ifelse(value < 0, "−", ""), "&#36;", sprintf("%.2f", abs(value)))
}
