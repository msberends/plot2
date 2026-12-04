# ===================================================================== #
#  An R package for Fast 'ggplot2' Plotting:                            #
#  https://github.com/msberends/plot2                                   #
#                                                                       #
#  This R package is free software; you can freely use and distribute   #
#  it for both personal and commercial purposes under the terms of the  #
#  GNU General Public License version 2.0 (GNU GPL-2), as published by  #
#  the Free Software Foundation.                                        #
#                                                                       #
#  We created this package for both routine data analysis and academic  #
#  research and it was publicly released in the hope that it will be    #
#  useful, but it comes WITHOUT ANY WARRANTY OR LIABILITY.              #
# ===================================================================== #

#' Add Plot Element
#' 
#' Quickly and conveniently add a new 'geom' to an existing `plot2`/`ggplot` model. Like [plot2()], these functions support tidy evaluation, meaning that variables can be unquoted. Better yet, they can contain any function with any output length, or any vector. They can be added using the pipe (new base \R's `|>` or tidyverse's `%>%`).
#' @param plot A `ggplot2` plot.
#' @param type A `ggplot2` geom name, all geoms are supported. Full function names can be used (e.g., `"geom_line"`), but they can also be abbreviated (e.g., `"l"`, `"line"`). These geoms can be abbreviated by their first character: area (`"a"`), boxplot (`"b"`), column (`"c"`), histogram (`"h"`), jitter (`"j"`), line (`"l"`), point (`"p"`), ribbon (`"r"`), violin (`"v"`).
#' @param mapping A mapping created with [`aes()`][ggplot2::aes()] to pass on to the geom.
#' @param linetype,linewidth,shape,size,width,... Arguments passed on to the geom.
#' @param data Data to use in mapping.
#' @param move Number of layers to move the newly added geom down; the sign is ignored. For example, `move = 1` (or `move = -1`) places the new geom directly below the layer that was on top before it was added. Use [move_layer()] for other changes in the order of layers.
#' @param inherit.aes A [logical] to indicate whether the default aesthetics should be inherited, rather than combining with them.
#' @param legend.value Text to show in an additional legend that will be created. Since `ggplot2` does not support this directly, an invisible layer is added to create the legend.
#' @importFrom ggplot2 is_ggplot aes
#' @rdname add_type
#' @return a `ggplot` object
#' @export
#' @examples 
#' p <- iris |>
#'   plot2(x = Sepal.Length,
#'         y = Sepal.Width,
#'         category = Species,
#'         zoom = TRUE)
#'   
#' # if not specifying x or y, current plot data are taken
#' p |> add_line()
#' 
#' p |> add_smooth()
#'   
#' # single values for add_line() will plot 'hline' or 'vline';
#' # set `colour` to ignore the colours of the `category`,
#' # and use `legend.value` to add a legend
#' p |> 
#'   add_line(y = mean(Sepal.Width),
#'            colour = "red",
#'            legend.value = "Average")
#'
#' # also works with facets
#' iris |>
#'   plot2(x = Sepal.Length,
#'         y = Sepal.Width,
#'         facet = Species) |>
#'   add_line(y = mean(Sepal.Width),
#'            legend.value = "Average")
#' 
#' # multiple values will plot multiple lines
#' p |> 
#'   add_line(y = quantile(Sepal.Width, c(0.25, 0.5, 0.75)),
#'            colour = c("red", "black", "red"),
#'            linewidth = 1)
#'   
#' # use move to move the new layer down
#' p |> 
#'   add_point(size = 5,
#'             colour = "lightgrey",
#'             move = -1)
#' 
#' # any mathematical transformation of current values is supported
#' df <- data.frame(var_1 = 1:25,
#'                  var_2 = round(100 + 25 * sin(1:25), 1),
#'                  var_3 = rep(LETTERS[1:5], times = 5))
#' df |>
#'   plot2(var_1, var_2) |> 
#'   add_line(y = mean(var_2), 
#'            linetype = 3,
#'            legend.value = "Average") |>
#'   add_col(y = var_2 / 5,
#'           width = 0.25,
#'           colour = "blue",
#'           legend.value = "This *is* **some** symbol: $beta$")
#' 
#' # plotting error bars was never easier: just reference the lower and upper values
#' df$error1 <- df$var_2 * 0.9
#' df$error2 <- df$var_2 * 1.1
#' df |> 
#'   plot2(var_1, var_2, var_3, type = "col", datalabels = FALSE, alpha = 0.25, width = 0.75) |> 
#'   add_errorbar(error1, error2)
add_type <- function(plot, type = NULL, mapping = aes(), ..., data = NULL, move = 0) {
  if (!is_ggplot(plot)) {
    stop("`plot` must be a ggplot2 object.", call. = FALSE)
  }
  type <- validate_type(type[1L])
  if (type == "") {
    stop("`type` must be set for `add_type()`", call. = FALSE)
  }
  
  args <- list(...)
  if (length(args) == 1 && is.list(args[[1]])) {
    args <- args[[1]]
  }
  # "data" can also be in "args", so:
  if (is.null(data)) {
    data <- args$data
  }
  args$data <- NULL
  # without data in the plot and in this call, there is nothing to draw (#52)
  plot_data <- attr(plot, "data", exact = TRUE) %or% plot$data
  if (is.null(data) && (inherits(plot_data, "waiver") || NROW(plot_data) == 0)) {
    plot2_warning("The plot has no data and no ", font_arg("data"), " was given, so no ",
                  font_code("type = \"", gsub("geom_", "", type), "\""), " layer was added")
    return(plot)
  }
  args <- utils::modifyList(list(mapping = mapping, data = data), args)
  args <- args[!vapply(FUN.VALUE = logical(1), args, is.null)]
  
  geom_fn <- geom_function(type)
  p <- plot +
    do.call(geom_fn, args = args)
  if (move != 0) {
    p <- move_layer(p, move = -abs(move))
  }
  p
}

NA_missing_ <- structure(NA, class = c("missing", "logical"))

#' @importFrom dplyr across any_of arrange as_tibble bind_cols first group_by mutate reframe select
new_geom_data <- function(plot, x, y, ..., colour_missing, inherit.aes) {
  if (!is.null(plot$mapping$colour) && isTRUE(colour_missing)) {
    category_name <- rlang::as_label(plot$mapping$colour)
    colour_unique <- unique(plot$data[[category_name]])
  } else {
    category_name <- NULL
    colour_unique <- ""
  }
  
  # the public vars() method of the facet, not its internal params (#49)
  if (length(plot$facet$vars()) > 0) {
    facet_name <- plot$facet$vars()[1]
    facet_unique <- unique(plot$data[[facet_name]])
  } else {
    facet_name <- NULL
    facet_unique <- ""
  }
  
  # split the x-part and x-part, so that even `add_point(y = 1:4, x = 1:3)` is possible with expand.grid()
  x_part <- plot$data |>
    mutate(`_row_index` = seq_len(nrow(plot$data))) |>
    # this also works if category is NULL:
    group_by(across(any_of(c(category_name, facet_name)))) |> 
    reframe(x = {{ x }},
            `_row_index` = first(`_row_index`)) |> 
    arrange(`_row_index`) |> 
    select(-`_row_index`)
  y_part <- plot$data |>
    mutate(`_row_index` = seq_len(nrow(plot$data))) |>
    # this also works if category is NULL:
    group_by(across(any_of(c(category_name, facet_name)))) |> 
    reframe(y = {{ y }},
            `_row_index` = first(`_row_index`)) |> 
    arrange(`_row_index`) |> 
    select(-`_row_index`)
  
  if (NROW(x_part) == NROW(y_part)) {
    new_df <- x_part |> 
      bind_cols(y_part |> select(-any_of(colnames(x_part))))
  } else if ("x" %in% colnames(x_part) && "y" %in% colnames(y_part)) {
    new_df <- expand.grid(x = x_part$x,
                          y = y_part$y) |> 
      as_tibble()
    category_name <- NULL
    facet_name <- NULL
  } else if ("x" %in% colnames(x_part)) {
    new_df <- x_part
  } else if ("y" %in% colnames(y_part)) {
    new_df <- y_part
  } else {
    stop("Something went wrong - plot data could not be determined", call. = FALSE)
  }
  
  has_category <- !is.null(category_name) && !isFALSE(inherit.aes)
  has_x <- "x" %in% colnames(new_df)
  has_y <- "y" %in% colnames(new_df)
  
  if (length(colnames(new_df)) == 0) {
    # something went wrong - get the original data
    x_name <- rlang::as_label(plot$mapping$x)
    y_name <- rlang::as_label(plot$mapping$y)
    new_df <- plot$data |> select(any_of(c(x_name, y_name, category_name)))
    has_x <- "x" %in% colnames(new_df)
    has_y <- "y" %in% colnames(new_df)
  }
  
  if (!has_x && !has_y) {
    # just used e.g. `plot_object |> add_line()`
    inherit.aes <- TRUE
    x_name <- rlang::as_label(plot$mapping$x)
    y_name <- rlang::as_label(plot$mapping$y)
    new_df <- plot$data |> select(any_of(c(x_name, y_name, category_name)))
  }
  
  if (is.null(inherit.aes)) {
    # at this point, if we don't need to inherit, then make sure we don't
    inherit.aes <- FALSE
  }
  
  if (inherit.aes == FALSE && !has_x && has_y && NROW(plot$data) == NROW(new_df$y)) {
    # add x to data
    new_df <- new_df |>
      bind_cols(plot$data |>
                  select(x = rlang::as_label(plot$mapping$x)))
    has_x <- TRUE
  }
  if (inherit.aes == FALSE && !has_y && has_x && NROW(plot$data) == NROW(new_df$x)) {
    # add y to data
    new_df <- new_df |>
      bind_cols(plot$data |>
                  select(y = rlang::as_label(plot$mapping$y)))
    has_y <- TRUE
  }
  
  # additional parameters
  dots <- list(...)
  dots <- dots[vapply(FUN.VALUE = logical(1), dots, function(x) !identical(x, NA_missing_))]
  params <- list(inherit.aes = inherit.aes)
  params <- c(params, dots)
  if (has_category) {
    params <- utils::modifyList(params, list(colour = NULL, fill = NULL))
  }
  
  out <- list(plot = plot,
              has_category = has_category,
              has_x = has_x,
              has_y = has_y,
              is_single_x = has_x && !has_y && (NROW(new_df) == length(colour_unique) || NROW(new_df) == 1),
              is_single_y = has_y && !has_x && (NROW(new_df) == length(colour_unique) || NROW(new_df) == 1),
              is_single_xy = has_y && has_x && (NROW(new_df) == length(colour_unique) || NROW(new_df) == 1),
              plotdata_is_length_x = has_x && NROW(plot$data) == NROW(new_df$x),
              plotdata_is_length_y = has_y && NROW(plot$data) == NROW(new_df$y),
              params = params,
              mapping = setup_aes(x = if (has_x) "x" else rlang::as_label(plot$mapping$x),
                                   y = if (has_y) "y" else rlang::as_label(plot$mapping$y),
                                   group = 1),
              data = if (inherit.aes) NULL else new_df,
              new_df = new_df)
  
  if (!colour_missing && !has_category) {
    out$params$colour <- list(...)$colour
  } else if (has_category) {
    out$mapping <- setup_aes(out$mapping, colour = category_name)
  }
  
  if (!is.null(out$params$colour)) {
    out$params$colour <- get_colour(out$params$colour)
  }
  if (!is.null(out$params$fill)) {
    out$params$fill <- get_colour(out$params$fill)
  }
  
  return(out)
}

#' @rdname add_type
#' @importFrom dplyr n_distinct
#' @importFrom ggplot2 aes geom_line is_ggplot scale_linetype_manual
#' @param x,y aesthetic arguments
#' @param colour,colour_fill colour of the line or column, will be evaluated with [get_colour()]. If `colour_fill` is missing but `colour` is given, `colour_fill` will inherit the colour set with `colour`.
#' @details The function [add_line()] will add:
#' * [`geom_hline()`][ggplot2::geom_hline()] if only `y` is provided and it contains one unique value;
#' * [`geom_vline()`][ggplot2::geom_vline()] if only `x` is provided and it contains one unique value;
#' * [`geom_line()`][ggplot2::geom_line()] in all other cases.
#' @export
add_line <- function(plot, y = NULL, x = NULL, colour = getOption("plot2.colour", "ggplot2"), linetype, linewidth, ..., inherit.aes = NULL, move = 0, legend.value = NULL) {
  if (!is_ggplot(plot)) {
    stop("`plot` must be a ggplot2 object.", call. = FALSE)
  }
  if (inherits(attr(plot, "data", exact = TRUE), "waiver") || NROW(attr(plot, "data", exact = TRUE)) == 0) {
    return(plot)
  }
  if (missing(linetype)) {
    linetype <- NA_missing_
  }
  if (missing(linewidth)) {
    linewidth <- NA_missing_
  }
  geom_data <- new_geom_data(plot, x = {{ x }}, y = {{ y }},
                             colour = colour, linetype = linetype, linewidth = linewidth, ...,
                             colour_missing = missing(colour), inherit.aes = inherit.aes)
  
  if (geom_data$has_y && ((!geom_data$has_x && !geom_data$plotdata_is_length_y) || n_distinct(geom_data$new_df$y) == 1)) {
    type <- "hline"
    mapping <- setup_aes(yintercept = "y", colour = geom_data$plot$mapping$colour)
    geom_data$params$inherit.aes <- NULL
  } else if (geom_data$has_x && ((!geom_data$has_y && !geom_data$plotdata_is_length_x) || n_distinct(geom_data$new_df$x) == 1)) {
    type <- "vline"
    mapping <- setup_aes(xintercept = "x", colour = geom_data$plot$mapping$colour)
    geom_data$params$inherit.aes <- NULL
  } else {
    type <- "line"
    mapping <- geom_data$mapping
  }
  
  if (is.null(geom_data$data) && geom_data$has_category) {
    # update the group mapping in line geoms
    mapping <- setup_aes(mapping, group = mapping$colour)
  }
  
  p <- add_type(plot = geom_data$plot,
                type = type,
                data = geom_data$data,
                mapping = mapping,
                params = geom_data$params,
                move = move)
  
  if (!is.null(legend.value)) {
    if (is.expression(validate_title(legend.value, markdown = TRUE))) {
      label_fn <- md_to_expression
    } else {
      label_fn <- function(x) x
    }
    linetype <- ifelse(identical(linetype, NA_missing_), "solid", linetype)
    p <- p +
      geom_line(data = data.frame(x = c(Inf, Inf), y = c(Inf, Inf), group = c(legend.value, legend.value)),
                mapping = aes(x = x, y = y, linetype = group, group = group),
                colour = get_colour(colour[1L]),
                linewidth = validate_linewidth(geom_data$params$linewidth, type = "geom_line", type_backup = "geom_line"),
                na.rm = TRUE,
                inherit.aes = FALSE) +
      scale_linetype_manual(name = NULL, values = stats::setNames(linetype, legend.value), labels = label_fn)
  }
  
  p
}

#' @rdname add_type
#' @importFrom ggplot2 aes geom_point is_ggplot scale_shape_manual
#' @export
add_point <- function(plot, y = NULL, x = NULL, colour = getOption("plot2.colour", "ggplot2"), size, shape, ..., inherit.aes = NULL, move = 0, legend.value = NULL) {
  if (!is_ggplot(plot)) {
    stop("`plot` must be a ggplot2 object.", call. = FALSE)
  }
  if (inherits(attr(plot, "data", exact = TRUE), "waiver") || NROW(attr(plot, "data", exact = TRUE)) == 0) {
    return(plot)
  }
  if (missing(size)) {
    size <- NA_missing_
  }
  if (missing(shape)) {
    shape <- NA_missing_
  }
  geom_data <- new_geom_data(plot, x = {{ x }}, y = {{ y }},
                             colour = colour, size = size, shape = shape, ...,
                             colour_missing = missing(colour), inherit.aes = inherit.aes)
  
  p <- add_type(plot = geom_data$plot,
                type = "point",
                data = geom_data$data,
                mapping = geom_data$mapping,
                params = geom_data$params,
                move = move)
  
  if (!is.null(legend.value)) {
    if (is.expression(validate_title(legend.value, markdown = TRUE))) {
      label_fn <- md_to_expression
    } else {
      label_fn <- function(x) x
    }
    p <- p +
      geom_point(data = data.frame(x = c(Inf, Inf), y = c(-Inf, -Inf), group = c(legend.value, legend.value)),
                 mapping = aes(x = x, y = y, shape = group, group = group),
                 colour = get_colour(colour[1L]),
                 size = validate_size(geom_data$params$size, type = "geom_point", type_backup = "geom_point"),
                 na.rm = TRUE,
                 inherit.aes = FALSE) +
      scale_shape_manual(name = NULL, values = stats::setNames(16, legend.value), labels = label_fn)
  }
  
  p
}

#' @rdname add_type
#' @importFrom ggplot2 aes geom_col is_ggplot scale_linewidth_manual
#' @export
add_col <- function(plot, y = NULL, x = NULL, colour = getOption("plot2.colour", "ggplot2"), colour_fill, width, ..., inherit.aes = NULL, move = 0, legend.value = NULL) {
  if (!is_ggplot(plot)) {
    stop("`plot` must be a ggplot2 object.", call. = FALSE)
  }
  if (inherits(attr(plot, "data", exact = TRUE), "waiver") || NROW(attr(plot, "data", exact = TRUE)) == 0) {
    return(plot)
  }
  if (missing(colour_fill)) {
    fill <- colour
  } else {
    fill <- colour_fill
  }
  if (missing(width)) {
    width <- NA_missing_
  }
  geom_data <- new_geom_data(plot, x = {{ x }}, y = {{ y }},
                             colour = colour, fill = fill, width = width, ...,
                             colour_missing = missing(colour), inherit.aes = inherit.aes)
  
  p <- add_type(plot = geom_data$plot,
                type = "column",
                data = geom_data$data,
                mapping = geom_data$mapping,
                params = geom_data$params,
                move = move)
  
  if (!is.null(legend.value)) {
    if (is.expression(validate_title(legend.value, markdown = TRUE))) {
      label_fn <- md_to_expression
    } else {
      label_fn <- function(x) x
    }
    p <- p +
      geom_col(data = data.frame(x = c(Inf, Inf), y = c(Inf, Inf), group = c(legend.value, legend.value)),
               mapping = aes(x = x, y = y, linewidth = group, group = group),
               colour = get_colour(colour[1L]),
               fill = get_colour(colour[1L]),
               na.rm = TRUE,
               inherit.aes = FALSE) +
      scale_linewidth_manual(name = NULL, values = stats::setNames(0.25, legend.value), labels = label_fn)
  }
  
  p
}

#' @rdname add_type
#' @param min,max minimum (lower) and maximum (upper) values of the error bars
#' @importFrom dplyr across any_of arrange group_by mutate reframe select
#' @importFrom ggplot2 is_ggplot
#' @details
#' The function [add_errorbar()] only adds error bars to the `y` values, see *Examples*.
#' @export
add_errorbar <- function(plot, min, max, colour = getOption("plot2.colour", "ggplot2"), width = 0.5, ..., inherit.aes = NULL, move = 0) {
  if (!is_ggplot(plot)) {
    stop("`plot` must be a ggplot2 object.", call. = FALSE)
  }
  if (inherits(attr(plot, "data", exact = TRUE), "waiver") || NROW(attr(plot, "data", exact = TRUE)) == 0) {
    return(plot)
  }
  if (!is.null(plot$mapping$colour) && missing(colour)) {
    category_name <- rlang::as_label(plot$mapping$colour)
    colour_unique <- unique(plot$data[[category_name]])
  } else {
    category_name <- NULL
    colour_unique <- ""
  }
  
  new_df <- plot$data |>
    mutate(`_row_index` = seq_len(nrow(plot$data))) |>
    # this also works if category is NULL:
    group_by(across(any_of(category_name))) |> 
    reframe(ymin = {{ min }},
            ymax = {{ max }},
            `_row_index` = `_row_index`) |> 
    arrange(`_row_index`) |> 
    select(-`_row_index`)
  
  new_df$x <- plot$data[[rlang::as_label(plot$mapping$x)]]
  
  # carry the facet columns, so that the error bars are drawn in the right panels
  facet_names <- plot$facet$vars()
  for (facet_name in intersect(facet_names, colnames(plot$data))) {
    new_df[[facet_name]] <- plot$data[[facet_name]]
  }
  
  # never inherit the plot mapping by default: it refers to columns that new_df lacks, such as `group` (#94)
  if (isTRUE(inherit.aes)) {
    mapping <- setup_aes(x = "x", ymin = "ymin", ymax = "ymax")
  } else if (!is.null(category_name)) {
    # has category
    inherit.aes <- FALSE
    mapping <- setup_aes(x = "x", ymin = "ymin", ymax = "ymax", colour = category_name)
  } else {
    inherit.aes <- FALSE
    mapping <- setup_aes(x = "x", ymin = "ymin", ymax = "ymax")
  }

  # build additional parameters
  params <- list(inherit.aes = inherit.aes)
  if (!missing(colour) && isFALSE(inherit.aes)) {
    params <- c(params, list(colour = get_colour(colour)))
  }
  params <- c(params, list(width = width))
  if (length(list(...)) > 0) {
    params <- c(params, list(...))
  }
  
  add_type(plot = plot,
           type = "errorbar",
           data = new_df,
           mapping = mapping,
           params = params,
           move = move)
}


#' @rdname add_type
#' @inheritParams ggplot2::geom_smooth
#' @importFrom ggplot2 aes geom_line is_ggplot scale_linetype_manual
#' @export
add_smooth <- function(plot, y = NULL, x = NULL, colour = getOption("plot2.colour", "ggplot2"), linetype, linewidth, formula, method, se, ..., inherit.aes = NULL, move = 0, legend.value = NULL) {
  if (!is_ggplot(plot)) {
    stop("`plot` must be a ggplot2 object.", call. = FALSE)
  }
  if (inherits(attr(plot, "data", exact = TRUE), "waiver") || NROW(attr(plot, "data", exact = TRUE)) == 0) {
    return(plot)
  }
  if (missing(linetype)) {
    linetype <- NA_missing_
  }
  if (missing(linewidth)) {
    linewidth <- NA_missing_
  }
  geom_data <- new_geom_data(plot, x = {{ x }}, y = {{ y }},
                             colour = colour, linetype = linetype, linewidth = linewidth, ...,
                             colour_missing = missing(colour), inherit.aes = inherit.aes)
  
  if (!missing(formula)) {
    geom_data$params$formula <- formula
  }
  if (!missing(method)) {
    geom_data$params$method <- method
  }
  if (!missing(se)) {
    geom_data$params$se <- se
  }
  
  continuous_category <- is.null(geom_data$data) && geom_data$has_category &&
    !is.null(geom_data$mapping$colour) &&
    tryCatch({
      category_values <- rlang::eval_tidy(geom_data$mapping$colour, data = plot$data)
      is.numeric(category_values) && !is.factor(category_values)
    }, error = function(e) FALSE)
  if (isTRUE(continuous_category)) {
    # a continuous category (e.g. a colour gradient of years) has no groups to fit a line
    # for: fit one line per facet, in a neutral colour unless a colour was set
    geom_data$mapping$colour <- NULL
    geom_data$mapping$fill <- NULL
    geom_data$mapping$group <- rlang::quo(1)
    if (missing(colour)) {
      geom_data$params$colour <- "grey35"
      geom_data$params$fill <- "grey35"
    }
  } else if (is.null(geom_data$data) && geom_data$has_category) {
    # update the group mapping in line geoms
    geom_data$mapping <- setup_aes(geom_data$mapping, group = geom_data$mapping$colour)
  }

  if (missing(method)) {
    # choose the method as ggplot2 does (loess below 1000 values per group), but here, as plot2()
    # does, so that ggplot2 does not report its choice when printing
    smooth_data <- if (is.null(geom_data$data)) plot$data else geom_data$data
    group_cols <- c(if (!is.null(geom_data$mapping$colour)) rlang::as_label(geom_data$mapping$colour),
                    plot$facet$vars())
    group_cols <- intersect(group_cols, colnames(smooth_data))
    max_group <- if (length(group_cols) > 0) {
      max(c(0, table(interaction(smooth_data[group_cols], drop = TRUE))))
    } else {
      NROW(smooth_data)
    }
    geom_data$params$method <- if (max_group < 1000) "loess" else "gam"
    plot2_message("Using ", font_code(paste0("method = \"", geom_data$params$method, "\"")),
                  " since the largest group has ", ifelse(max_group < 1000, "fewer than", "at least"),
                  " 1000 values")
  }
  if (missing(formula) && is.character(geom_data$params$method)) {
    geom_data$params$formula <- if (geom_data$params$method == "gam") y ~ s(x, bs = "cs") else y ~ x
  }

  p <- add_type(plot = geom_data$plot,
                type = "smooth",
                data = geom_data$data,
                mapping = geom_data$mapping,
                params = geom_data$params,
                move = move)
  
  if (!is.null(legend.value)) {
    if (is.expression(validate_title(legend.value, markdown = TRUE))) {
      label_fn <- md_to_expression
    } else {
      label_fn <- function(x) x
    }
    linetype <- ifelse(identical(linetype, NA_missing_), "solid", linetype)
    p <- p +
      geom_line(data = data.frame(x = rep(legend_dummy_x(p), 2), y = c(Inf, Inf), group = c(legend.value, legend.value)),
                mapping = aes(x = x, y = y, linetype = group),
                colour = get_colour(colour[1L]),
                linewidth = validate_linewidth(geom_data$params$linewidth, type = "geom_line", type_backup = "geom_line"),
                na.rm = TRUE,
                inherit.aes = FALSE) +
      scale_linetype_manual(name = NULL, values = stats::setNames(linetype, legend.value), labels = label_fn)
  }
  
  p
}

#' Add Simple Features to a Plot
#'
#' Add an 'sf' object (simple features, such as geographic areas, lines or points) as a new layer to an existing `plot2`/`ggplot` plot, for example to draw borders or locations on top of a map. This requires the `sf` package.
#' @inheritParams add_type
#' @param sf_data an 'sf' [data.frame]
#' @param size Size of point geometries.
#' @param linewidth Width of the lines and borders.
#' @param ... Arguments passed on to [ggplot2::geom_sf()], such as `linetype`.
#' @param datalabels a column of `sf_data` to add as label below the points
#' @param datalabels.colour,datalabels.size,datalabels.angle,datalabels.font properties of `datalabels`
#' @param datalabels.nudge_y if `datalabels` is not `NULL`, the amount of vertical adjustment of the datalabels in the units of the coordinate reference system (positive value: more to the North, negative value: more to the South), e.g. metres for EPSG:28992 and degrees for EPSG:4326. The default is `0`.
#' @importFrom dplyr mutate n_distinct
#' @importFrom ggplot2 aes geom_sf geom_sf_text is_ggplot
#' @return A [`ggplot`][ggplot2::ggplot()] object.
#' @seealso [add_type()] for the other `add_*()` functions.
#' @export
#' @examples
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   netherlands |> 
#'     plot2(colour_fill = "viridis", colour_transparency = 0.75) |>
#'     # add the same sf object, but now with empty fill and other options
#'     add_sf(netherlands,
#'            colour = "black",
#'            colour_fill = NA,
#'            linetype = 2,
#'            linewidth = 0.5)
#' }
add_sf <- function(plot,
                   sf_data,
                   colour = getOption("plot2.colour_sf", "grey50"),
                   colour_fill = getOption("plot2.colour_sf_fill", getOption("plot2.colour", "ggplot2")),
                   size = 2,
                   linewidth = 0.1,
                   datalabels = NULL,
                   datalabels.colour = "black",
                   datalabels.size = 3,
                   datalabels.angle = 0,
                   datalabels.font = getOption("plot2.font"),
                   datalabels.nudge_y = 0,
                   ...,
                   inherit.aes = FALSE) {
  
  if (inherits(attr(plot, "data", exact = TRUE), "waiver") || NROW(attr(plot, "data", exact = TRUE)) == 0) {
    return(plot)
  }
  
  rlang::check_installed("sf")
  loadNamespace("sf")
  
  if (!is_ggplot(plot)) {
    stop("`plot` must be a ggplot2 object.", call. = FALSE)
  }
  # the geometry column can have any name (#96)
  geometry_col <- names(plot$data)[vapply(plot$data, inherits, logical(1), what = "sfc")][1]
  if (is.na(geometry_col)) {
    stop("`plot` must be a ggplot2 object based on geographic data.", call. = FALSE)
  }
  
  # force sf type
  sf_data <- sf::st_as_sf(sf_data)
  
  crs <- c(plot = as.character(sf::st_crs(plot$data[[geometry_col]]))[1],
           add = as.character(sf::st_crs(sf_data))[1])
  if (n_distinct(crs) > 1) {
    plot2_warning("The coordinate reference system (CRS) of ", font_arg("plot"), " and ", font_arg("sf_data"), " are different, transforming ", font_arg("sf_data"), " to ", crs[1])
    sf_data <- sf::st_transform(sf_data, crs = crs[1])
  }
  crs <- crs[1]
  
  p <- plot +
    geom_sf(data = sf_data,
            inherit.aes = inherit.aes,
            size = size,
            linewidth = linewidth,
            colour = get_colour(colour),
            fill = get_colour(colour_fill),
            ...)
  
  if (tryCatch(!is.null(datalabels), error = function(e) TRUE)) {
    
    if (abs(datalabels.nudge_y) > 0.25 && sf::st_is_longlat(sf_data)) {
      plot2_message(font_code(paste0("datalabels.nudge_y = ", datalabels.nudge_y)),
                    " might be very ", ifelse(datalabels.nudge_y < 0, "low", "high"),
                    " for the current coordinate reference system (", crs, ")")
    }
    
    sf_data <- sf_data |> 
      mutate(`_var_datalabels` = {{ datalabels }})
    
    datalabels.font <- suppressMessages(validate_font(datalabels.font))
    
    p <- p +
      geom_sf_text(aes(label = `_var_datalabels`),
                   data = sf_data,
                   inherit.aes = inherit.aes,
                   size = datalabels.size,
                   family = datalabels.font,
                   angle = datalabels.angle,
                   nudge_y = datalabels.nudge_y,
                   colour = get_colour(datalabels.colour),
                   fun.geometry = function(x) {
                     x[!sf::st_is_valid(x)] <- sf::st_point()
                     suppressWarnings(sf::st_point_on_surface(sf::st_zm(x)))
                   })
    if (!identical(datalabels.font, "")) {
      # a custom font: showtext is switched on when the plot is drawn (#23)
      p <- as_plot2_font(p)
    }
  }
  p
}

legend_dummy_x <- function(plot) {
  # an invisible x value for legend-only layers, of the same class as the x axis (#97)
  x <- tryCatch(plot$data[[rlang::as_label(plot$mapping$x)]], error = function(e) NULL)
  if (inherits(x, "Date")) {
    as.Date(Inf)
  } else if (inherits(x, "POSIXt")) {
    as.POSIXct(Inf, origin = "1970-01-01")
  } else {
    Inf
  }
}
