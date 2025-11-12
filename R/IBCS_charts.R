#' IBCS charts colour list
#' @param grid gridlines colour
#' @param AC actuals colour
#' @param PY previous year or cycle colour
#' @param negative negative variance colour
#' @param positive positive variance colour
#' @description returns a list of colours for use in IBCS charts
#' @export

ibcs_plot_palette <- function(
      grid = "#7d7d7d",
      AC = "#3e3e3e",
      PY = "#7d7d7d",
      negative = "#e73d1c",
      positive = "#95b22c"
) {
  return(list(grid = grid, AC = AC, PY = PY, negative = negative, positive = positive))
}


#' IBCS charts text styles
#' @param label_style marquee label style
#' @param title_style marquee title style
#' @description returns a list of text styles for use in IBCS charts
#' @export

ibcs_plot_styles <- function(
  label_style = NULL,
  title_style = NULL
) {
  if (is.null(label_style)) {
  label_style <- marquee::modify_style(
  marquee::classic_style(
    margin = marquee::trbl(0, marquee::em(0.5))
  ), "body",
  size = 16,
  background = "transparent",
  family = "Recursive Sans Linear Static"
  )
}
  if(is.null(title_style)) {
    title_style <- marquee::style_set(
      base = marquee::base_style(),
      body = marquee::style(
        family = "Open Sans",
        margin = marquee::trbl(0, marquee::em(0.5)),
        size = 20,
        lineheight = rel(1.2),
        background = "transparent"
      ),
      str = marquee::style(weight = "bold")
    )
  }
  return(list(label_style = label_style, title_style = title_style))
}



#' Calculate plot data for an IBCS AC-PY dataset
#' @param dataset a dataframe or tibble with 3 columns: category, AC(this year actuals), PY(previous year or cycle)
#' @param category character column name of the categorical variable
#' @param AC character name of the AC variable
#' @param PY character name of the PY variable
#' @param sort_col character name of the sorting variable. Choose from: "YOY", "pct_YOY", NULL. When NULL, sort by AC. Defaults to NULL
#' @param .colours list named list of colours defaults to `ibcs_plot_palette()`
#' @param .style list named list of marquee styles. title_style for the chart title and label_style for the remaining marquee elements. defaults to `ibcs_plot_styles()`
#' @export
#' @import marquee
#' @import ggplot2
#' @import dplyr
#' @importFrom stats median
#' @importFrom stats quantile
#' @importFrom rlang :=

get_ibcs_plot_data <- function(
    dataset,
    category,
    AC = "AC",
    PY = "PY",
    AC_label_format = NULL,
    YOY_label_format = NULL,
    pct_YOY_label_format = NULL,
    sort_col = NULL,
    .colours = NULL,
    .style = NULL) {

  if (is.null(AC_label_format)) {
    AC_label_format <- "%.2f"}

  if (is.null(YOY_label_format)) {
  YOY_label_format <- "%+.2f"
}

  if (is.null(pct_YOY_label_format)) {
  pct_YOY_label_format <- "%+.1f"
}


  # Check that dataset has the required columns
  required_cols <- c(category, AC, PY)
  if (!all(required_cols %in% names(dataset))) {
    stop(glue::glue("dataset is missing one or more required columns: {required_cols[!(required_cols %in% names(dataset))]}"))
  }
  # Define and validate colour list
  required_colours <- c("grid", "AC", "PY", "negative", "positive")
  if (is.null(.colours)) {
    colours <- ibcs_plot_palette()
  } else {
    missing_colours <- setdiff(required_colours, names(.colours))
    if (length(missing_colours) > 0) {
      stop(glue::glue("The provided .colours list is missing: {paste(missing_colours, collapse = ', ')}"))
    }
    colours <- .colours
  }

  if (is.null(sort_col)) {
    sort_col <- AC
  }

  # Check that sort_col is a valid column name
  if (!(sort_col %in% c(AC, "YOY", "pct_YOY"))) {
    stop(glue::glue("sort_col '{sort_col}' sort_col must be one of: {AC}, 'YOY', or 'pct_YOY'"))
  }

  # Define themes
  ibcs_theme <-
    unifrog::unifrog_theme(
      base_size = 20,
      axis = "y",
      axis_col = colours$grid,
      grid = FALSE
    ) +
    ggplot2::theme(
      axis.title.x = marquee::element_marquee(hjust = 0.5),
      axis.title.y = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_blank()
    )

  ibcs_var_theme <-
    unifrog::unifrog_theme(
      base_size = 20,
      axis = FALSE,
      grid = FALSE
    ) +
    ggplot2::theme(
      axis.title.x = marquee::element_marquee(hjust = 0.5),
      axis.title.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_blank()
    )


  # Determine Breaks
  vbreaks <- seq(nrow(dataset) - 5, nrow(dataset) %% 5, -5)
  vbreaks <- vbreaks[vbreaks > 0] + 0.5

  # Styling
  if (is.null(.style)) {
    .style <- ibcs_plot_styles()
  }
  if (!(all(c("label_style", "title_style") %in% names(.style)))) {
    stop(glue::glue("'.style' must contain named elements 'label_style' and 'title_style'"))
  }
  label_style <- .style$label_style
  title_style <- .style$title_style

  # Calculate Plot 1 Data
  processed <-
    dataset |>
    mutate({{ category }} := forcats::fct_reorder(.data[[category]], desc(.data[[{{ AC }}]]))) |>
    rowwise() |>
    mutate(
      p1_xmin = min(c(.data[[AC]], .data[[PY]]), na.rm = TRUE),
      p1_xmax = max(c(.data[[AC]], .data[[PY]]), na.rm = TRUE)
    ) |>
    ungroup()
  # Calculate Plot 2 Data
  processed <-
    processed |>
    mutate(
      YOY = .data[[AC]] - .data[[PY]],
      pct_YOY = (.data[[AC]] / .data[[PY]]) - 1,
      colour = if_else(.data$YOY > 0, colours$positive, colours$negative)
    )

  ## Calculate Outliers
  outliers <-
    processed |>
    summarise(
      YOY_outlier = median(.data$YOY) + 1.5 * (quantile(.data$YOY, 0.75) - quantile(.data$YOY, 0.25)),
      pct_YOY_outlier = median(.data$pct_YOY) + 1.5 * (quantile(.data$pct_YOY, 0.75) - quantile(.data$pct_YOY, 0.25))
    )

  p2_outlier <- pull(outliers, .data$YOY_outlier)
  p3_outlier <- pull(outliers, .data$pct_YOY_outlier)

  ## Plot 2 data
  processed <-
    processed |>
    mutate(
      YOY_trimmed = case_when(
        .data$YOY < 0 & abs(.data$YOY) > p2_outlier ~ -1 * p2_outlier,
        .data$YOY > 0 & abs(.data$YOY) > p2_outlier ~ p2_outlier,
        .default = .data$YOY
      ),
      YOY_outlier = .data$YOY != .data$YOY_trimmed,
      YOY_outlier_label = if_else(.data$YOY_trimmed > 0 & .data$YOY_outlier, "\u25B6", "\u25C0"),
      hjust = case_when(.data$YOY < 0 ~ 1,
                        .data$YOY > 0 ~ 0,
        .default = 0.01
      ),
      YOY_label_text = sprintf(YOY_label_format, .data$YOY),
      AC_label_text = sprintf(AC_label_format, .data[[AC]]),
      YOY_var_label_text = marquee::marquee_glue("{.data$AC_label_text} ({.data$YOY_label_text})")
    )
  processed <-
    processed |>
    mutate(
      YOY_label_text = case_when(
        !.data$YOY_outlier ~ marquee::marquee_glue("{.data$YOY_label_text}"),
        hjust == 0 ~ marquee::marquee_glue("[.data$YOY_label_text] {[.data$colour] [.data$YOY_outlier_label]}", .open = "[", .close = "]"),
        hjust == 1 ~ marquee::marquee_glue("{[.data$colour] [.data$YOY_outlier_label]} [.data$YOY_label_text]", .open = "[", .close = "]")
      )
    )
  ## Plot 3 data
  processed <-
    processed |>
    mutate(
      pct_YOY_trimmed = case_when(
        .data$pct_YOY < 0 & abs(.data$pct_YOY) > p3_outlier ~ -1 * p3_outlier,
        .data$pct_YOY > 0 & abs(.data$pct_YOY) > p3_outlier ~ p3_outlier,
        .default = .data$pct_YOY
      ),
      pct_YOY_outlier = .data$pct_YOY != .data$pct_YOY_trimmed,
      pct_YOY_outlier_label = if_else(.data$pct_YOY_trimmed > 0, "\u25B8", "\u25C2"),
      pct_YOY_label_text = case_when(
        !.data$pct_YOY_outlier ~ marquee::marquee_glue("{sprintf(pct_YOY_label_format, 100 * .data$pct_YOY)}"),
        hjust == 0 ~ marquee::marquee_glue("[sprintf(pct_YOY_label_format
, 100 * .data$pct_YOY)] {[.data$colour] [.data$pct_YOY_outlier_label]}", .open = "[", .close = "]"),
        hjust == 1 ~ marquee::marquee_glue("{[.data$colour] [.data$pct_YOY_outlier_label]} [sprintf(pct_YOY_label_format
, 100 * .data$pct_YOY)]", .open = "[", .close = "]")
      )
    )

  ## Remove helper columns
  # processed <-ll
  #   processed |>
  #   select(-c(YOY_outlier, YOY_outlier_label, pct_YOY_outlier, pct_YOY_outlier_label))

  processed <-
    processed |>
    mutate({{ category }} := forcats::fct_reorder(.data[[category]], .data[[sort_col]]))

  datanames <-
    processed |>
    select({{ category }}, {{ AC }}, {{ PY }}) |>
    names()

  return(
    list(
      data = processed,
      p2_outlier = p2_outlier,
      p3_outlier = p3_outlier,
      AC_name = datanames[2],
      PY_name = datanames[3],
      category_name = datanames[1],
      vbreaks = vbreaks,
      colours = colours,
      styles = list(label_style = label_style, title_style = title_style),
      themes = list(ibcs_theme = ibcs_theme, ibcs_var_theme = ibcs_var_theme)
    )
  )
}

#' Plot the AC-PY bar chart from ibcs_plot_data
#' @param ibcs_plot_data list named list returned from get_ibcs_plot_data
#' @param integrated_variance logical
#' @import marquee
#' @import ggplot2
#' @import patchwork

plot_ibcs_bar <- function(
    ibcs_plot_data,
    integrated_variance = FALSE) {

  # Get variables from ibcs_plot_data
  processed <- ibcs_plot_data$data
  category <- ibcs_plot_data$category_name
  AC <- ibcs_plot_data$AC_name
  PY <- ibcs_plot_data$PY_name
  colours <- ibcs_plot_data$colours
  styles <- ibcs_plot_data$styles
  themes <- ibcs_plot_data$themes

  p1 <-
    processed |>
    ggplot(aes(
      x = .data[[PY]],
      y = .data[[category]]
    )) +
    geom_hline(yintercept = ibcs_plot_data$vbreaks, color = colours$grid, linewidth = 0.25)
  if (integrated_variance) {
    p1 <-
      p1 +
      geom_col(
        aes(
          x = .data$p1_xmax,
          # y = .data[[ category ]],
          fill = .data$colour
        ),
        color = "transparent",
        width = 0.4,
        position = position_nudge(y = -0.1)
      ) +
      geom_col(
        aes(x = .data[[PY]]),
        fill = colours$PY,
        width = 0.2,
        position = position_nudge(y = 0.2)
      ) +
      geom_col(
        aes(x = .data[[AC]]),
        fill = colours$AC,
        width = 0.2,
        position = position_nudge(y = 0.2)
      ) +
      geom_col(
        aes(x = .data$p1_xmin),
        fill = colours$AC,
        width = 0.4,
        position = position_nudge(y = -0.1)
      ) +
      geom_marquee(
        aes(
          x = .data$p1_xmax,
          y = .data[[category]],
          label = .data$YOY_var_label_text
        ),
        style = styles$label_style,
        hjust = 0,
        vjust = 0.5
      ) +
      scale_fill_identity()
  }
  if (!integrated_variance) {
    p1 <- p1 +
      geom_marquee(
        aes(
          x = .data$p1_xmax,
          y = .data[[category]],
          label = .data$AC_label_text
        ),
        style = styles$label_style,
        hjust = 0,
        vjust = 0.5
      )
    p1 <- p1 +
      geom_col(
        aes(x = .data[[PY]]),
        fill = colours$PY,
        width = 0.4,
        position = position_nudge(y = 0.1)
      ) +
      geom_col(
        aes(x = .data[[AC]]),
        fill = colours$AC,
        width = 0.4,
        position = position_nudge(y = -0.1)
      ) +
      geom_text(
        aes(
          x = .data[[PY]] / 2,
          y = .data[[category]]
        ),
        label = PY,
        data = slice_max(processed, .data[[category]], n = 1),
        nudge_y = 0.5
      ) +
      geom_text(
        aes(
          x = .data[[AC]] / 2,
          y = .data[[category]]
        ),
        label = AC,
        data = slice_min(processed, .data[[category]], n = 1),
        nudge_y = -0.5
      )
  }
  p1 <- p1 +
    labs(x = str_glue("**{ibcs_plot_data$AC_name} - {ibcs_plot_data$PY_name}**")) +
    scale_y_discrete(expand = expansion(add = 1)) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.25)), position = "top") +
    themes$ibcs_theme +
    theme(axis.text.y = element_marquee(style = styles$label_style))

  return(p1)
}

#' Plot the variance bar chart from ibcs_plot_data
#' @param ibcs_plot_data list named list returned from get_ibcs_plot_data
#' @import marquee
#' @import ggplot2
#' @import patchwork

plot_ibcs_var <- function(
    ibcs_plot_data) {
  # Add sorting
  processed <-
    ibcs_plot_data$data
  category <- ibcs_plot_data$category_name
  AC <- ibcs_plot_data$AC_name
  PY <- ibcs_plot_data$PY_name
  colours <- ibcs_plot_data$colours
  styles <- ibcs_plot_data$styles
  themes <- ibcs_plot_data$themes

  p2 <-
    processed |>
    ggplot(aes(x = .data$YOY_trimmed, y = .data[[category]])) +
    geom_hline(yintercept = ibcs_plot_data$vbreaks, color = colours$grid, linewidth = 0.25) +
    geom_col(aes(fill = ibcs_plot_data$data$colour), width = 0.4) +
    geom_vline(aes(xintercept = 0),
      color = ibcs_plot_data$colours$PY,
      linewidth = 1
    ) +
    geom_marquee(
      aes(
        x = .data$YOY_trimmed,
        hjust = .data$hjust,
        label = .data$YOY_label_text
      ),
      style = styles$label_style
    ) +
    labs(x = str_glue("**\u0394{ibcs_plot_data$PY_name}**")) +
    scale_fill_identity(labels) +
    scale_colour_identity() +
    scale_y_discrete(expand = expansion(add = 1)) +
    scale_x_continuous(limits = c(-1.8 * ibcs_plot_data$p2_outlier, 1.8 * ibcs_plot_data$p2_outlier), position = "top") +
    themes$ibcs_var_theme
  return(p2)
}

#' Plot the relative variance bar chart from ibcs_plot_data
#' @param ibcs_plot_data list named list returned from get_ibcs_plot_data
#' @import marquee
#' @import ggplot2
#' @import patchwork

plot_ibcs_relative_variance <- function(
    ibcs_plot_data) {
  # Add sorting
  processed <-
    ibcs_plot_data$data
  category <- ibcs_plot_data$category_name
  AC <- ibcs_plot_data$AC_name
  PY <- ibcs_plot_data$PY_name
  colours <- ibcs_plot_data$colours
  styles <- ibcs_plot_data$styles
  themes <- ibcs_plot_data$themes

  p3 <-
    processed |>
    ggplot(aes(x = .data$pct_YOY_trimmed, y = .data[[category]])) +
    geom_hline(yintercept = ibcs_plot_data$vbreaks, color = colours$grid, linewidth = 0.25) +
    geom_vline(aes(xintercept = 0),
      color = colours$PY,
      linewidth = 0.75
    ) +
    geom_marquee(
      aes(
        x = .data$pct_YOY_trimmed,
        hjust = .data$hjust,
        label = .data$pct_YOY_label_text
      ),
      style = styles$label_style
    ) +
    geom_point(color = colours$AC, size = 4, shape = 15) +
    geom_col(aes(fill = .data$colour), width = 1 / 20) +
    labs(x = str_glue("**% \u0394{ibcs_plot_data$PY_name}**")) +
    scale_fill_identity(labels) +
    scale_colour_identity() +
    scale_y_discrete(expand = expansion(add = 1)) +
    scale_x_continuous(limits = c(-1.8 * ibcs_plot_data$p3_outlier, 1.8 * ibcs_plot_data$p3_outlier), position = "top") +
    themes$ibcs_var_theme
  return(p3)
}


#' Plot the AC-PY bar char with variance bars from ibcs_plot_data
#' @param ibcs_plot_data list named list returned from get_ibcs_plot_data
#' @param integrated_variance logical
#' @param show_pct logical
#' @param integrated_variance logical
#' @param separate_plots logical (default: FALSE) if TRUE returns a list of 3 plots (p1 (AC-PY), p2 (variance), p3(pct_variance)). When FALSE, returns a combined plot
#' @export
#' @import marquee
#' @import ggplot2
#' @import patchwork


plot_ibcs_plot_data <- function(
    ibcs_plot_data,
    integrated_variance = FALSE,
    show_pct = TRUE,
    separate_plots = FALSE) {
  p1 <- plot_ibcs_bar(
    ibcs_plot_data,
    integrated_variance
  )

  p2 <- plot_ibcs_var(
    ibcs_plot_data
  )

  p3 <- plot_ibcs_relative_variance(
    ibcs_plot_data
  )

  if (separate_plots) {
    plots <- list(bar = p1, var = p2, relative_var = p3)
    return(plots)
  }
  if (show_pct & !integrated_variance) {
    plots <- (p1 + p2 + p3) +
      patchwork::plot_layout(widths = c(0.5, 0.25, 0.25))
    return(plots)
  }

  if (!show_pct & !integrated_variance) {
    plots <- (p1 + p2) +
      patchwork::plot_layout(widths = c(0.6, 0.4))
    return(plots)
  }

  if (show_pct & integrated_variance) {
    plots <- (p1 + p3) +
      patchwork::plot_layout(widths = c(0.6, 0.4))
    return(plots)
  }

  if (!show_pct & integrated_variance) {
    plots <- (p1)
    return(plots)
  }
}
