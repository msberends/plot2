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

viridisLite_colours <- c("viridis", "magma", "inferno", "plasma", "cividis", "rocket", "mako", "turbo")

#' Get (and Register) Colours from \R, Viridis and More
#'
#' Retrieves, expands, and prints colours or palettes from \R, `viridisLite`, or user-defined sources, with support for registering and unregistering custom colour sets for (automatic) reuse in plots.
#' @param x Colour or colour palette name. Input can be:
#' * One of the colourblind-safe `viridisLite` palettes: `r paste0('\n  - \u0060"', viridisLite_colours, '"\u0060', collapse = "")`
#' * `"ggplot2"`, which gives the colours that ggplot2 itself would use, i.e. the same as not setting a colour
#' * One of the built-in \R palettes from [grDevices::palette.pals()], such as `"R4"`, `"Okabe-Ito"` or `"Tableau 10"`, or one of `"topo"`, `"heatmap"`, `"rainbow"`, `"terrain"`, `"greyscale"`, `"grayscale"`
#' * One of the built-in [colours()] in \R (even case-insensitive), such as `"bisque"`, `"cornsilk4"`, `"lightcoral"`, `"salmon2"`, `"slateblue"`
#' * One of the pre-registered colours using [register_colour()] (case-insensitive)
#' 
#' An invalid colour gives a warning and is replaced by grey, while valid colours and names are kept. A single unknown name, such as a mistyped palette, is replaced by the default colours. [register_colour()] gives an error for invalid colours.
#' @param length Size of the vector to be returned.
#' @param transparency Amount of transparency (0 = solid, 1 = fully transparent).
#' @details 
#' ### Limitless Palette Length
#' A palette from \R will be expanded where needed, so even `get_colour("R4", length = 20)` will work, despite "R4" only supporting a maximum of eight colours.
#' @return [get_colour()] returns a [character] vector in HTML format (i.e., `"#AABBCC"`) with new class `colour`. [register_colour()] and [unregister_colour()] are called for their side effect and return `NULL` invisibly.
#' @rdname colour
#' @export
#' @examples
#' get_colour(c("red", "tan1", "#ffa", "FFAA00"))
#' 
#' old_par <- par(mar = c(0.5, 2.5, 1.5, 0)) # set plot margins for below plots
#' 
#' # all colourblind-safe colour palettes from the famous viridisLite package
#' barplot(1:7,
#'         col = get_colour("viridis", 7))
#' barplot(1:7,
#'         col = get_colour("magma", 7))
#'
#' barplot(8:1,
#'         col = get_colour("R4", 8),
#'         main = "Some palettes have only 8 colours...")
#' barplot(20:1,
#'         col = get_colour("R4", 20),
#'         main = "Not anymore!")
#' par(old_par) # restore the plot margins
get_colour <- function(x, length = 1, transparency = 0) {
  
  if (is.null(x)) {
    # transparent white
    return(structure(rep("#FFFFFF00", length),
                     class = c("colour", "character")))
  }
  
  transparency <- as.double(transparency)
  length <- as.double(length)
  if (all(is.na(length))) {
    stop("length must be a numeric value", call. = FALSE)
  }
  
  if ((length(x) > 1 && length != 1) | (length > 1 && length(x) != 1)) {
    stop("Either the length of `x`, or `length` must be 1", call. = FALSE)
  }
  
  x_names <- names(x) # required for named colour vectors such as in ggplot2 and plot2
  x <- unname(x)
  
  # NA: should become transparent white
  x_na <- is.na(x)
  x[x_na] <- "#FFFFFF"
  
  if (length(x) == 1) {
    
    # registered names are matched case-insensitively, like R's colour names (#100)
    if (tolower(x) %in% tolower(names(plot2_env$reg_cols))) {
      x <- plot2_env$reg_cols[[match(tolower(x), tolower(names(plot2_env$reg_cols)))]]
      if (length(x) < length) {
        x <- grDevices::colorRampPalette(x)(length)
        # plot2_caution("Colour palette expanded using grDevices::colorRampPalette()")
      }
      x <- x[seq_len(length)]
      # no early return: transparency and NA handling below apply to every branch (#108)
      
    } else if (x %in% viridisLite_colours) {
      rlang::check_installed("viridisLite")
      x <- viridisLite::viridis(length, option = x)
      
    } else if (tolower(x) %in% tolower(c("R", grDevices::palette.pals()))) {
      if (toupper(x) == "R") {
        x <- "R4"
      }
      if (tolower(x) == "ggplot2" && length == 1) {
        # ggplot2's own default for a single colour (grey35)
        new_cols <- "#595959"
      } else if (tolower(x) == "ggplot2") {
        # "ggplot2" stands for not setting a colour, so use ggplot2's own hue spacing,
        # which depends on the number of colours, not R's fixed "ggplot2" palette
        new_cols <- scales::hue_pal()(length)
      } else {
        new_cols <- tryCatch(grDevices::palette.colors(length, palette = x),
                             error = function(e) NULL,
                             warning = function(w) NULL)
        if (is.null(new_cols)) {
          # failed or returned a warning, so now try to expand the colour palette with an 8-sized basis
          new_cols <- grDevices::colorRampPalette(grDevices::palette.colors(8, palette = x))(length)
          # plot2_caution("Colour palette expanded using grDevices::colorRampPalette()")
        }
      }
      # no early return: transparency and NA handling below apply to every branch (#108)
      x <- unname(new_cols)
      
    } else if (x == "topo") {
      x <- grDevices::topo.colors(length)
    } else if (x == "heatmap") {
      x <- grDevices::heat.colors(length)
    } else if (x == "rainbow") {
      x <- grDevices::rainbow(length)
    } else if (x == "terrain") {
      x <- grDevices::terrain.colors(length)
    } else if (x %in% c("greyscale", "grayscale")) {
      x <- grDevices::grey.colors(length)
    }
    
    if (length > 1 & length(x) == 1) {
      x <- rep(x, length = length)
    }
    
  }
  
  # replace R colour names with HTML code
  if (any(tolower(x) %in% grDevices::colours())) {
    x[tolower(x) %in% grDevices::colours()] <- sapply(as.list(as.data.frame(grDevices::col2rgb(tolower(x[tolower(x) %in% grDevices::colours()])))),
                                           function(rgb) grDevices::rgb(red = rgb[1], green = rgb[2], blue = rgb[3], maxColorValue = 255))
  }
  # replace pre-registered colour names with HTML code
  reg <- tolower(x) %in% tolower(names(plot2_env$reg_cols))
  if (any(reg)) {
    x[reg] <- vapply(plot2_env$reg_cols[match(tolower(x[reg]), tolower(names(plot2_env$reg_cols)))],
                     function(cols) cols[1L], FUN.VALUE = character(1))
  }
  
  # support #ffa -> #ffffaa
  shorts <- grepl("^#?[0-9A-Fa-f]{3}$", x, perl = TRUE)
  if (any(shorts)) {
    x[shorts] <- vapply(strsplit(sub("^#", "", x[shorts]), ""),
                        function(ch) paste0("#", paste0(ch, ch, collapse = "")),
                        FUN.VALUE = character(1))
  }
  
  # support fffaa -> #fffaa
  missing_hastag <- grepl("^[0-9A-Fa-f]{6}$", x, perl = TRUE)
  if (any(missing_hastag)) {
    x[missing_hastag] <- paste0("#", x[missing_hastag])
  }
  
  # some colours add FF as transparency to HTML colour - remove them
  x[which(nchar(x) > 7 & x %like% "FF$")] <- substr(x[which(nchar(x) > 7 & x %like% "FF$")], 1, 7)
  
  invalid <- !grepl("^#[0-9A-Fa-f]{6}([0-9A-Fa-f]{2})?$", x, perl = TRUE)
  if (any(invalid)) {
    inv <- unique(x[invalid])
    if (length(inv) == 1 && all(invalid) && length(x_names) == 0) {
      # one unknown name, such as a mistyped palette: use the default colours
      plot2_warning("Invalid colour (\"", inv, "\") replaced with the default colours")
      x <- unname(as.character(get_colour("ggplot2", length = length(x))))
    } else {
      # replace only the invalid colours, keeping the valid ones, the names and the length (#100)
      plot2_warning("Invalid colour", ifelse(length(inv) != 1, "s", ""), " (", toString(paste0('"', inv, '"')), ") replaced with grey")
      x[invalid] <- "#595959"
    }
  }
  
  if (length > length(x)) {
    # misses some colours, so fill with greys that are 70-95% white
    plot2_warning("Missing ", length - length(x), " colours, filling with random light greys")
    x <- c(x[1:length(x)],
           grDevices::grey.colors(length - length(x), start = 0.7, end = 0.95))
  }
  
  # so everything is now hexadecimal; paste alpha (transparency) to it
  if (transparency > 0 & any(nchar(x) == 7)) {
    transparency <- toupper(as.hexmode(round((1 - transparency) * 255)))
    if (nchar(transparency) == 1) {
      transparency <- paste0("0", transparency)
    }
    x[nchar(x) == 7] <- paste0(x[nchar(x) == 7], transparency)
  }
  
  # support NA - make them white and transparent
  x[x_na] <- "#FFFFFF00"
  
  x <- toupper(unname(x))
  names(x) <- x_names
  structure(x, class = c("colour", "character"))
}

#' @rdname colour
#' @param ... Named vectors with known, valid colours. They must be coercible with [get_colour()].
#' @details
#' 
#' ### Registering Colours In Another Package
#' 
#' To register/unregister colours in another package, add something like this to a package file `R/zzz.R`:
#' 
#' ```r
#' #' @importFrom plot2 register_colour
#' .onLoad <- function(...) {
#'   register_colour(
#'     my_colour1  = "#007A8A",
#'     my_colour2  = "#2E8540",
#'     my_colour3  = "#5B3FA8",
#'     my_colours  = c("my_colour1", "my_colour2", "my_colour3"))
#' 
#'   # set as default upon package load
#'   options(plot2.colour = "my_colours",
#'           plot2.colour_font_secondary = "my_colour1")
#' }
#'
#' #' @importFrom plot2 unregister_colour
#' .onUnload <- function(...) {
#'   unregister_colour("^my_colour") # this is a regular expression
#'   options(plot2.colour = NULL,
#'           plot2.colour_font_secondary = NULL)
#' }
#' ```
#' 
#' Do not forget to add `plot2` to `Imports:` in the `DESCRIPTION` file of your package.
#' 
#' @export
#' @examples
#' 
#' 
#' # Registering Colours --------------------------------------------------
#' 
#' # to register colours, use named input - the values will be evaluated
#' # with get_colour()
#' get_colour("red123")
#' register_colour(red123 = "red", red456 = "#ff0000", red789 = "f00")
#' get_colour("red123")
#' get_colour("red456")
#' get_colour("red789")
#' 
#' # you can also register a group name
#' register_colour(red_group = c("red123", "ff4400", "red3", "red4"))
#' get_colour("red_group")
#' get_colour("red_group", 3)
#' 
#' # Registering colours is ideal for your (organisational) style in plots.
#' # Let's say these are your style:
#' register_colour(navy_blue = "#1F3A93",
#'                 burnt_orange = "#D35400",
#'                 forest_green = "#2C6F47",
#'                 goldenrod_yellow = "#DAA520",
#'                 slate_grey = "#708090",
#'                 plum_purple = "#8E4585")
#' 
#' # Then register the whole colour list too:
#' register_colour(my_organisation = c("navy_blue", "burnt_orange",
#'                                     "forest_green", "goldenrod_yellow",
#'                                     "slate_grey", "plum_purple"))
#' # Check that it works:
#' get_colour("my_organisation", length = 6)
#' 
#' # Now use it in plots as you like:
#' iris |>
#'   plot2(x = Species, y = where(is.double), colour = "my_organisation")
#' 
#' # Or even set the option to use it in any future plot:
#' old_options <- options(plot2.colour = "my_organisation")
#' 
#' iris |>
#'   plot2(x = Species, y = where(is.double))
#' 
#' # restore the previous option
#' options(old_options)
#' 
#' # unregister colours with a regular expression on their names
#' unregister_colour("^red")
#' unregister_colour("^my_organisation$")
#' unregister_colour("^(navy_blue|burnt_orange|forest_green|goldenrod_yellow|slate_grey|plum_purple)$")
register_colour <- function(...) {
  dots <- list(...)
  if (length(dots) == 1 && is.null(names(dots)) && !is.null(names(dots[[1]]))) {
    dots <- as.list(dots[[1]])
  }
  
  n_colours <- 0
  n_sets <- 0
  
  for (i in seq_along(dots)) {
    name <- names(dots)[i]
    if (is.null(name) || name == "") {
      stop("Input must be named", call. = FALSE)
    }
    
    if (anyNA(dots[[i]])) {
      stop("Input must not be NA, and must be known, valid colours", call. = FALSE)
    }
    # an invalid colour is an error here, not a grey replacement (#100)
    out <- tryCatch(as.character(suppressMessages(get_colour(dots[[i]]))),
                    plot2_warning = function(w) {
                      stop("`", name, "` must contain known, valid colours, not: ",
                           toString(paste0('"', dots[[i]], '"')), call. = FALSE)
                    })
    
    if (length(out) == 1) {
      n_colours <- n_colours + 1
    } else {
      n_sets <- n_sets + 1
    }
    
    # Store as a named list
    plot2_env$reg_cols <- plot2_env$reg_cols[names(plot2_env$reg_cols) != name]
    plot2_env$reg_cols[[name]] <- out
  }
  
  msg_parts <- c()
  if (n_colours > 0) msg_parts <- c(msg_parts, paste0(n_colours, " colour", ifelse(n_colours > 1, "s", "")))
  if (n_sets > 0)    msg_parts <- c(msg_parts, paste0(n_sets, " colour set", ifelse(n_sets > 1, "s", "")))
  
  message(paste(msg_parts, collapse = " and "), " registered.")
}

#' @rdname colour
#' @param regex A [regular expression][base::regex] to unregister colours.
#' @export
unregister_colour <- function(regex) {
  len <- length(plot2_env$reg_cols)
  plot2_env$reg_cols <- plot2_env$reg_cols[which(names(plot2_env$reg_cols) %unlike% regex)]
  changed <- len - length(plot2_env$reg_cols)
  message(changed, " colour", ifelse(changed == 1, "", "s"), " unregistered.")
}

#' @rdname colour
#' @param white A number between `[0, 1]` to add white to `x`.
#' @export
#' @examples
#' 
#' 
#' # Use add_white() to add white to existing colours:
#' colours <- get_colour("R4", 6)
#' colours
#' add_white(colours, 0.25)
#' add_white(colours, 0.5)
#' add_white(colours, 0.75)
#' 
#' add_white("red", 0)     # 100% red
#' add_white("red", 1/256)
#' add_white("red", 1/128)
#' add_white("red", 1/64)
#' add_white("red", 1/32)
#' add_white("red", 1/16)
#' add_white("red", 1/8)
#' add_white("red", 1/4)
#' add_white("red", 1/2)
#' add_white("red", 1)     # 100% white
add_white <- function(x, white) {
  white <- min(1000, max(1, 1000 - (white * 1000)))
  out <- unname(vapply(FUN.VALUE = character(1),
                       x,
                       function(y) grDevices::colorRampPalette(c("white", y))(1000)[white]))
  get_colour(out)
}

get_registered_colour <- function(name) {
  name <- name[1L]
  if (!name %in% names(plot2_env$reg_cols)) {
    stop("colour not registered: ", name, call. = FALSE)
  }
  get_colour(plot2_env$reg_cols[[which(names(plot2_env$reg_cols) == name)]])
}

#' @method as.character colour
#' @noRd
#' @export
as.character.colour <- function(x, ...) {
  substr(unclass(x), 1, 9)
}

#' @method print colour
#' @noRd
#' @export
print.colour <- function(x, ...) {
  tryCatch({
    if (any(nchar(as.character(x)) == 9)) {
      # some have transparency as last 2 characters
      str_length <- 9
    } else {
      str_length <- 7
    }
    y <- x
    nms <- substr(names(x), 1, str_length + 3)
    nms <- format(c(nms, strrep(" ", str_length + 4)), justify = "right")[seq_len(length(x))]
    cols <- substr(y[!is.na(x)], 1, str_length)
    y[!is.na(x)] <- paste0('"', cols, '"',
                           sapply(cols, function(z) as.character(cli::make_ansi_style(z, bg = TRUE)(" "))))
    max_print <- floor(options()$width / (str_length + 5)) + 1
    for (i in c(0:(length(y) / max_print))) {
      from <- i * max_print + 1
      to <- min(i * max_print + max_print, length(y))
      if (from <= length(y)) {
        ind <- seq(from = from, to = to, by = 1)
        formatted_index_nr <- formatC(from,
                                      width = ifelse(length(y) <= max_print, 1, nchar(length(y))))
        cat(
          # names, should they exist
          ifelse(!is.null(names(x)),
                 paste0(strrep(" ", nchar(formatted_index_nr) + 2), paste0(nms[ind], collapse = ""), "\n"),
                 ""),
          # index number
          paste0("[", formatted_index_nr, "]"),
          " ",
          # actual colours
          paste0(y[ind], " "), sep = "")
        cat("\n")
      }
    }
  }, error = function(e) print(unclass(x), ...))
  invisible(x)
}

#' @method rev colour
#' @noRd
#' @export
rev.colour <- function(x) {
  structure(stats::setNames(rev(as.character(x)), rev(names(x))),
            class = class(x))
}

#' @method [ colour
#' @noRd
#' @export
`[.colour` <- function(x, i, ...) {
  # keep the class when subsetting (#102)
  structure(unclass(x)[i], class = class(x))
}

#' @method [[ colour
#' @noRd
#' @export
`[[.colour` <- function(x, i, ...) {
  structure(unclass(x)[[i]], class = class(x))
}

#' @method rep colour
#' @noRd
#' @export
rep.colour <- function(x, ...) {
  structure(rep(as.character(x), ...),
            class = class(x))
}

#' @method unique colour
#' @noRd
#' @export
unique.colour <- function(x, ...) {
  if (is.null(names(x))) {
    return(get_colour(unique(as.character(x))))
  }
  out <- data.frame(vals = as.character(x),
                    nms = names(x),
                    stringsAsFactors = FALSE)
  out$uniq <- paste(out$vals, out$nms)
  out <- unique(out, fromLast = TRUE)
  get_colour(stats::setNames(out$vals, out$nms))
}

#' @method c colour
#' @noRd
#' @export
c.colour <- function(...) {
  get_colour(unlist(lapply(list(...), as.character)))
}

#' @exportS3Method vctrs::vec_cast
vec_cast.colour.colour <- function(x, to, ...) {
  get_colour(x)
}
#' @exportS3Method vctrs::vec_cast
vec_cast.character.colour <- function(x, to, ...) {
  unclass(x)
}
#' @exportS3Method vctrs::vec_cast
vec_cast.colour.character <- function(x, to, ...) {
  get_colour(x)
}

