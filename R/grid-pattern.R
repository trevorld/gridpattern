#' Create patterned grobs by pattern name
#'
#' `grid.pattern()` draws patterned shapes onto the graphic device.
#' `patternGrob()` returns the grid grob objects.
#' `names_pattern` is a character vector of builtin patterns.
#'
#' Here is a list of the various patterns supported:
#'
#' \describe{
#' \item{ambient}{Noise array patterns onto the graphic device powered by the `ambient` package.
#'                See [grid.pattern_ambient()] for more information.}
#' \item{aRtsy}{Patterns powered by the `aRtsy` package.
#'              See [grid.pattern_aRtsy()] for more information.}
#' \item{circle}{Circle geometry patterns.
#'               See [grid.pattern_circle()] for more information.}
#' \item{crosshatch}{Crosshatch geometry patterns.
#'                   See [grid.pattern_crosshatch()] for more information.}
#' \item{gradient}{Gradient array/geometry patterns.
#'                 See [grid.pattern_gradient()] for more information.}
#' \item{hatch}{Heraldic hatching patterns.
#'              See [grid.pattern_hatch()] for more information.}
#' \item{image}{Image array patterns.
#'              See [grid.pattern_image()] for more information.}
#' \item{line}{Line geometry patterns.
#'             See [grid.pattern_line()] for more information.}
#' \item{magick}{`imagemagick` array patterns.
#'               See [grid.pattern_magick()] for more information.}
#' \item{none}{Does nothing.
#'             See [grid::grid.null()] for more information.}
#' \item{pch}{Plotting character geometry patterns.
#'            See [grid.pattern_pch()] for more information.}
#' \item{placeholder}{Placeholder image array patterns.
#'                    See [grid.pattern_placeholder()] for more information.}
#' \item{plasma}{Plasma array patterns.
#'               See [grid.pattern_plasma()] for more information.}
#' \item{polygon_tiling}{Polygon tiling patterns.
#'                        See [grid.pattern_polygon_tiling()] for more information.}
#' \item{regular_polygon}{Regular polygon patterns.
#'                        See [grid.pattern_regular_polygon()] for more information.}
#' \item{rose}{Rose array/geometry patterns.
#'             See [grid.pattern_rose()] for more information.}
#' \item{stripe}{Stripe geometry patterns.
#'               See [grid.pattern_stripe()] for more information.}
#' \item{text}{Text array/geometry patterns.
#'             See [grid.pattern_text()] for more information.}
#' \item{wave}{Wave geometry patterns.
#'               See [grid.pattern_wave()] for more information.}
#' \item{weave}{Weave geometry patterns.
#'               See [grid.pattern_weave()] for more information.}
#' \item{Custom geometry-based patterns}{See [register_pattern()] and the \dQuote{Developing Patterns} vignette `vignette("developing-patterns", package = "gridpattern")` for more information.}
#' \item{Custom array-based patterns}{See [register_pattern()] and the \dQuote{Developing Patterns} vignette `vignette("developing-patterns", package = "gridpattern")` for more information.}
#' }
#'
#' @inheritParams grid::polygonGrob
#' @param pattern Name of pattern.  See Details section for a list of supported patterns.
#'                An `NA` pattern draws nothing (like `"none"`).
#'                Builtin patterns may also be referred to by their qualified name e.g. `"gridpattern::stripe"`
#'                and custom patterns registered by packages by `"pkg::name"`.
#'                A qualified name `"pkg::name"` (or a bare name preferred to a pattern of `{pkg}`,
#'                see [prefer_pattern()]) loads `{pkg}`'s namespace (if installed and not yet loaded)
#'                so it may register its patterns (like `pkg::fn` does).
#'                See [register_pattern()] for more information.
#' @param x A numeric vector or unit object specifying x-locations of the pattern boundary.
#' @param y A numeric vector or unit object specifying y-locations of the pattern boundary.
#' @param id A numeric vector used to separate locations in x, y into multiple boundaries.
#'           All locations within the same `id` belong to the same boundary.
#' @param ... Pattern parameters.
#' @param legend Whether this is intended to be drawn in a legend (key) or not.
#'               Either a logical value or a non-negative number:
#'               \describe{
#'                 \item{`FALSE` or `0`}{Not a legend key (the default).}
#'                 \item{`TRUE` or `1`}{A legend key drawn at the scale of the key.}
#'                 \item{A positive number `s`}{A legend key showing (the centre of) the pattern
#'                   as it would be drawn in an area `s` times the width and height of the key
#'                   i.e. the pattern is drawn in a centred viewport `s` times larger than the key
#'                   (and clipped to the boundary).
#'                   Relative lengths such as \dQuote{snpc} spacings and offsets are then `s` times
#'                   larger relative to the key while absolute lengths such as line widths, font sizes,
#'                   \dQuote{cm} units, and (a user-set) `pattern_res` are unchanged
#'                   (the default `pattern_res` is `s` times larger so array patterns resemble the plot panels).
#'                   This is what `{ggpattern}` uses so its legend keys resemble its plot panels.}
#'               }
#'               A numeric `legend` key is also zoomed by the `pattern_key_scale_factor` parameter (default `1`):
#'               the viewport is `legend * pattern_key_scale_factor` times larger than the key and
#'               if `pattern_units` isn't \dQuote{snpc} the pattern's `key_scaling` parameters
#'               (by default `pattern_spacing`, `pattern_xoffset`, and `pattern_yoffset`)
#'               are multiplied by (a power of) `pattern_key_scale_factor`
#'               (see the `key_scaling` argument of [register_pattern()]).
#'               A logical `legend` isn't zoomed by `pattern_key_scale_factor` (the caller zooms it if desired,
#'               as `{ggpattern}` 1.3.1 and earlier do) so `TRUE` and `1` differ if it isn't `1`
#'               (although the "magick" pattern scales its image by it either way).
#'               Pattern functions are always passed a logical `legend` value.
#' @param prefix Prefix to prepend to the name of each of the pattern parameters in `...`.
#'               For compatibility with `ggpattern` most underlying functions assume parameters beginning with `pattern_`.
#' @param default.units A string indicating the default units to use if `x` or `y`
#'                      are only given as numeric vectors.
#' @return A grid grob object (invisibly in the case of `grid.pattern()`).
#'         If `draw` is `TRUE` then `grid.pattern()` also draws to the graphic device as a side effect.
#' @examples
#'  print(names_pattern)
#'  \donttest{# May take more than 5 seconds on CRAN servers
#'  x_hex <- 0.5 + 0.5 * cos(seq(2 * pi / 4, by = 2 * pi / 6, length.out = 6))
#'  y_hex <- 0.5 + 0.5 * sin(seq(2 * pi / 4, by = 2 * pi / 6, length.out = 6))
#'
#'  # geometry-based patterns
#'  # 'stripe' pattern
#'  grid::grid.newpage()
#'  grid.pattern("stripe", x_hex, y_hex,
#'               colour="black", fill=c("yellow", "blue"), density = 0.5)
#'
#'  # Can alternatively use "gpar()" to specify colour and line attributes
#'  grid::grid.newpage()
#'  grid.pattern("stripe", x_hex, y_hex,
#'               gp = grid::gpar(col="blue", fill="red", lwd=2))
#'
#'  # 'weave' pattern
#'  grid::grid.newpage()
#'  grid.pattern("weave", x_hex, y_hex, type = "satin",
#'               colour = "black", fill = "lightblue", fill2 =  "yellow",
#'               density = 0.3)
#'
#'  # 'regular_polygon' pattern
#'  grid::grid.newpage()
#'  grid.pattern_regular_polygon(x_hex, y_hex, colour = "black",
#'                               fill = c("blue", "yellow", "red"),
#'                               shape = c("convex4", "star8", "circle"),
#'                               density = c(0.45, 0.42, 0.4),
#'                               spacing = 0.08, angle = 0)
#'
#'  # can be used to achieve a variety of 'tiling' effects
#'  grid::grid.newpage()
#'  grid.pattern_regular_polygon(x_hex, y_hex, color = "transparent",
#'                               fill = c("white", "grey", "black"),
#'                               density = 1.0, spacing = 0.1,
#'                               shape = "convex6", grid = "hex")
#'  if (suppressPackageStartupMessages(requireNamespace("magick", quietly = TRUE))) {
#'    # array-based patterns
#'    # 'image' pattern
#'    logo_filename <- system.file("img", "Rlogo.png" , package="png")
#'    grid::grid.newpage()
#'    grid.pattern("image", x_hex, y_hex, filename=logo_filename, type="fit")
#'  }
#'  if (suppressPackageStartupMessages(requireNamespace("magick", quietly = TRUE))) {
#'    # 'plasma' pattern (pseudorandom: seed it for a reproducible image)
#'    magick::magick_set_seed(42)
#'    grid::grid.newpage()
#'    grid.pattern("plasma", x_hex, y_hex, fill="green")
#'  }
#'  }
#' @seealso [prefer_pattern()] for the (classed) errors thrown for an unknown or ambiguous `pattern` name,
#'          [as.patternGrob()] for a pattern grob whose boundary is (the area of) a grid grob
#'          and \url{https://coolbutuseless.github.io/package/ggpattern/index.html}
#'          for more details on the `ggpattern` package.
#' @export
grid.pattern <- function(
	pattern = "stripe",
	x = c(0, 0, 1, 1),
	y = c(1, 0, 0, 1),
	id = 1L,
	...,
	legend = FALSE,
	prefix = "pattern_",
	default.units = "npc",
	name = NULL,
	gp = gpar(),
	draw = TRUE,
	vp = NULL
) {
	grob <- patternGrob(
		pattern,
		x,
		y,
		id,
		...,
		legend = legend,
		prefix = prefix,
		default.units = default.units,
		name = name,
		gp = gp,
		vp = vp
	)
	if (draw) {
		# throw any pattern resolution error before drawing
		# (errors while drawing leave the graphics device locked)
		if (is.null(grob$entry)) {
			resolve_grob_pattern(pattern)
		}
		grid.draw(grob)
	}
	invisible(grob)
}

#' @rdname grid.pattern
#' @export
names_pattern <- c(
	"ambient",
	"aRtsy",
	"circle",
	"crosshatch",
	"fill",
	"gradient",
	"hatch",
	"image",
	"line",
	"magick",
	"none",
	"pch",
	"placeholder",
	"plasma",
	"polygon_tiling",
	"regular_polygon",
	"rose",
	"stripe",
	"text",
	"wave",
	"weave"
)

#' @rdname grid.pattern
#' @export
patternGrob <- function(
	pattern = "stripe",
	x = c(0, 0, 1, 1),
	y = c(1, 0, 0, 1),
	id = 1L,
	...,
	legend = FALSE,
	prefix = "pattern_",
	default.units = "npc",
	name = NULL,
	gp = gpar(),
	draw = TRUE,
	vp = NULL
) {
	legend_scale(legend) # validate (but keep a logical `legend` logical, see `makeContent.pattern()`)
	args <- prefix_args(list(...), prefix)
	# validate early (errors while drawing leave the graphics device locked)
	# but `makeContent.pattern()` checks again in case of later edits or (custom) defaults
	check_units(args$pattern_units)
	# cache pattern resolved at creation (if possible) so redraws (e.g. resizing the device)
	# still work if the pattern is later unregistered or masked
	entry <- tryCatch(resolve_grob_pattern(pattern), error = function(e) NULL)
	# (anything else e.g. a grob is rejected by `validDetails.pattern()` with a hint)
	if (is.numeric(x)) {
		x <- unit(x, default.units)
	}
	if (is.numeric(y)) {
		y <- unit(y, default.units)
	}

	# the boundary is either the `x` / `y` units and `id` or (if non-`NULL`) a `boundary` grob
	# which is measured when drawn (see `as.patternGrob()`)
	gTree(
		pattern = pattern,
		x = x,
		y = y,
		id = id,
		boundary = NULL,
		args = args,
		entry = entry,
		entry_pattern = if (!is.null(entry)) pattern,
		legend = legend,
		name = name,
		gp = gp,
		vp = vp,
		cl = "pattern"
	)
}

# (grid validates a grob when it is created or edited: errors while drawing leave the graphics device locked)
#' @export
validDetails.pattern <- function(x) {
	has_boundary <- !is.null(x$boundary)
	has_coords <- !(is.null(x$x) && is.null(x$y) && is.null(x$id))
	if (has_boundary == has_coords) {
		abort(c(
			"The boundary of a `pattern` grob is either its `boundary` grob or its `x`, `y`, and `id` (not both nor neither).",
			i = "To edit the boundary of `as.patternGrob()` edit its `boundary` element."
		))
	}
	if (has_coords && !(is.unit(x$x) && is.unit(x$y))) {
		abort(c(
			"The `x` and `y` of a `pattern` grob must be unit objects.",
			i = if (is.grob(x$x) || is.grob(x$y)) {
				"Use `as.patternGrob()` for a pattern grob whose boundary is a grob."
			}
		))
	}
	if (has_boundary && !is.grob(x$boundary)) {
		abort("The `boundary` of a `pattern` grob must be a grid grob.")
	}
	# a boundary measured by `grobCoords()` (i.e. without its own `boundary_coords()` method)
	# needs the structure it returns in R 4.2
	if (has_boundary && !has_R4.2_grobCoords() && !has_boundary_coords(x$boundary)) {
		supported <- paste0("`", BOUNDARY_COORDS_CLASSES, "`")
		supported <- glue::glue_collapse(supported, sep = ", ", last = ", and ")
		abort(c(
			glue("Filling a `{class(x$boundary)[1L]}` grob with a pattern requires R (>= 4.2.0)."),
			i = glue("R 4.1 can only fill {supported} grobs with a pattern.")
		))
	}
	x
}

# The `vp` of a boundary grob is pushed within the pattern's `vp`
# (as if the boundary were drawn within a gTree with `vp`) so `makeContent.pattern()` measures
# the boundary in its own viewport: grid calls `makeContext()` just before pushing a grob's `vp`.
#' @export
makeContext.pattern <- function(x) {
	if (!is.null(x$boundary$vp)) {
		x$vp <- stack_vp(x$vp, x$boundary$vp)
		x$boundary$vp <- NULL
	}
	x
}

# the registry entry of the `pattern` of a pattern grob (see `resolve_pattern()`):
# an `NA` pattern draws nothing (like "none")
resolve_grob_pattern <- function(pattern) {
	if (rlang::is_scalar_atomic(pattern) && is.na(pattern)) {
		pattern <- "none"
	}
	resolve_pattern(pattern)
}

#' @export
makeContent.pattern <- function(x) {
	# use pattern cached at creation unless `pattern` has since been edited
	if (!is.null(x$entry) && identical(x$entry_pattern, x$pattern)) {
		entry <- x$entry
	} else {
		entry <- resolve_grob_pattern(x$pattern)
	}
	legend <- legend_scale(x$legend) # in case `legend` has since been edited
	# Only a numeric `legend` zooms by `pattern_key_scale_factor`:
	# older `{ggpattern}` (<= 1.3.1) passes `legend = TRUE` and zooms the key itself
	key_zoom <- is.numeric(x$legend) && legend > 0
	params <- complete_params(
		x$args,
		pattern = entry$name,
		gp = x$gp,
		defaults = entry$defaults,
		key_zoom = key_zoom,
		# (`%||%` for an entry cached in a grob created by an earlier {gridpattern} without `key_scaling`)
		key_scaling = entry$key_scaling %||% DEFAULT_KEY_SCALING
	)
	# needs to be called within active graphics device to guess R4.1 capabilities
	params <- get_R4.1_params(params)

	# a numeric legend key draws the pattern in a viewport `legend * pattern_key_scale_factor` times
	# larger than the key (and centred on it) so all relative lengths (spacing, offsets, amplitudes, ...)
	# scale together while absolute sizes (linewidth, fontsize, "cm" units) don't
	# (`complete_params()` instead zooms the pattern's absolute `key_scaling` parameters by `pattern_key_scale_factor`)
	s <- if (key_zoom) legend * params$pattern_key_scale_factor else legend

	vpm <- get_vp_measurements("in")
	boundary_vp <- NULL
	if (is_degenerate_viewport(vpm, zoom = if (s > 0) s else 1)) {
		# A zero-size viewport can still contain a boundary with absolute extents.
		fit <- if (isTRUE(min(vpm$width, vpm$height) == 0)) {
			pattern_boundary_viewport(x, vpm)
		}
		if (is.null(fit)) {
			return(setChildren(x, gList(nullGrob(name = "pattern_degenerate_viewport"))))
		}
		boundary <- fit$boundary
		boundary_vp <- fit$vp
		pushViewport(boundary_vp)
		on.exit(popViewport(), add = TRUE)
	} else {
		boundary <- pattern_boundary(x, "npc")
	}
	if (length(boundary$x) == 0L) {
		return(setChildren(x, gList(nullGrob(name = "pattern_empty_boundary"))))
	}
	xp <- boundary$x
	yp <- boundary$y
	id <- boundary$id
	masker <- boundary$masker

	# a numeric legend key's default resolution is also `s` times larger
	# so pixel-based patterns (e.g. "ambient", "magick") resemble those in the (`s` times larger) plot panels
	# (but a `masker` is drawn in this (key) viewport so its raster fallback keeps the unzoomed resolution)
	res <- params$pattern_res
	if (key_zoom && is_unset_res(x$args$pattern_res)) {
		res <- default_res(legend = TRUE)
		params$pattern_res <- s * res
	}
	if (s > 0 && s != 1) {
		# the pattern is computed in the `makeContent()` of a child whose `vp` is the larger viewport
		# (so grid pushes it) instead of pushing a viewport here
		grob <- gTree(
			entry = entry,
			params = params,
			xp = 0.5 + (xp - 0.5) / s,
			yp = 0.5 + (yp - 0.5) / s,
			id = id,
			vp = viewport(width = s, height = s, name = "pattern_legend"),
			cl = "pattern_legend"
		)
	} else {
		grob <- pattern_content(entry, params, xp, yp, id, legend = legend > 0)
	}
	if (!is.null(x$content_gp)) {
		# (e.g. `with_pattern()`'s pattern grobs draw their content but not measure their boundary
		# with grid's default graphical parameters)
		grob <- gTree(children = gList(grob), gp = x$content_gp, name = "pattern_content")
	}
	if (!is.null(masker)) {
		# the masker is drawn in this (e.g. key) viewport i.e. outside any zoomed legend viewport
		grob <- alphaMaskGrob(
			grob,
			masker,
			use_R4.1_masks = params$pattern_use_R4.1_masks,
			png_device = params$pattern_png_device,
			res = res,
			name = "pattern_mask"
		)
	}
	if (!is.null(boundary_vp)) {
		grob <- gTree(children = gList(grob), vp = boundary_vp)
	}
	setChildren(x, gList(grob))
}

# Measure in the original viewport before choosing a nonzero frame for the pattern.
pattern_boundary <- function(grob, units) {
	if (!is.null(grob$boundary)) {
		return(boundary_coords(grob$boundary, units))
	}
	list(
		x = convertX(grob$x, units, valueOnly = TRUE),
		y = convertY(grob$y, units, valueOnly = TRUE),
		id = grob$id,
		masker = NULL
	)
}

pattern_boundary_viewport <- function(grob, vpm) {
	boundary <- pattern_boundary(grob, "in")
	if (length(boundary$x) == 0L || !all(is.finite(c(boundary$x, boundary$y)))) {
		return(NULL)
	}
	x <- range(boundary$x)
	y <- range(boundary$y)
	width <- diff(x)
	height <- diff(y)
	if (
		!all(is.finite(c(width, height))) ||
			is_degenerate_viewport(list(width = width, height = height))
	) {
		return(NULL)
	}
	if (!is.null(boundary$masker)) {
		# A masker still draws in the original viewport's coordinates.
		original <- current.viewport()
		mask_vp <- viewport(
			x = unit(-x[1L], "in"),
			y = unit(-y[1L], "in"),
			width = unit(vpm$width, "in"),
			height = unit(vpm$height, "in"),
			xscale = original$xscale,
			yscale = original$yscale,
			just = c(0, 0)
		)
		boundary$masker <- gTree(children = gList(boundary$masker), vp = mask_vp)
	}
	boundary$x <- (boundary$x - x[1L]) / width
	boundary$y <- (boundary$y - y[1L]) / height
	vp <- viewport(
		x = unit(x[1L], "in"),
		y = unit(y[1L], "in"),
		width = unit(width, "in"),
		height = unit(height, "in"),
		just = c(0, 0),
		name = "pattern_bbox"
	)
	list(boundary = boundary, vp = vp)
}

# The outline of a pattern is its boundary (the pattern is drawn within it)
# so don't build the pattern (which may be slow and whose masked / rasterised children
# would give too large or no coordinates)
#' @export
grobCoords.pattern <- function(x, closed = TRUE, ...) {
	if (is.null(x$boundary)) {
		id <- rep_len(x$id, length(x$x))
		boundary <- polygonGrob(x$x, x$y, id = id, name = x$name, vp = x$vp)
	} else {
		# `grobCoords()` forces the boundary (like `measured_boundary()`) within its `vp`
		# (the pattern's then its own like `makeContext.pattern()`) before measuring it
		boundary <- filled_points(x$boundary)
		boundary$name <- x$name
		boundary$vp <- stack_vp(x$vp, x$boundary$vp)
	}
	grobCoords(boundary, closed, ...)
}

#' @export
makeContent.pattern_legend <- function(x) {
	grob <- pattern_content(x$entry, x$params, x$xp, x$yp, x$id, legend = TRUE)
	setChildren(x, gList(grob))
}

# computes the pattern grob in the current viewport given boundary `xp` / `yp` in "npc" units
pattern_content <- function(entry, params, xp, yp, id, legend) {
	# avoid weird errors with array patterns if there is an active device open
	current_dev <- grDevices::dev.cur()
	on.exit(restore_dev(current_dev), add = TRUE)

	# Nothing is visible in a viewport thinner than a device pixel
	# (e.g. a ggplot2 panel squeezed to nothing by a wide legend on a small device)
	# while the grids of patterns with the default "snpc" spacing would be huge
	# (and `seq()` errors follow once the width or height is zero, see issue #119).
	# Nor do we draw in a mirrored viewport (a negative width or height, almost always a layout overflow)
	# where relative units like "snpc" convert to negative lengths.
	vpm <- get_vp_measurements("in")
	if (is_degenerate_viewport(vpm)) {
		return(nullGrob(name = "pattern_degenerate_viewport"))
	}

	boundary_df <- create_polygon_df(xp, yp, id)

	if (!is.na(params$pattern_aspect_ratio)) {
		aspect_ratio <- params$pattern_aspect_ratio
	} else {
		aspect_ratio <- vpm$width / vpm$height
	}

	fn <- get_pattern_fn(entry)
	# (a pattern whose grid would be absurdly dense draws nothing instead, see `check_grid_density()`)
	tryCatch(
		fn(params, boundary_df, aspect_ratio, legend),
		gridpattern_grid_too_dense = function(cnd) nullGrob(name = "pattern_grid_too_dense")
	)
}

# `legend` as a (non-negative) scale with `FALSE` -> 0 and `TRUE` -> 1
legend_scale <- function(legend) {
	ok <- length(legend) == 1L &&
		(is.logical(legend) || is.numeric(legend)) &&
		is.finite(legend) &&
		legend >= 0
	if (!isTRUE(ok)) {
		abort("`legend` must be `TRUE`, `FALSE`, or a single non-negative number")
	}
	as.numeric(legend)
}
