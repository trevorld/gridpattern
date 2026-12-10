#' Fill the areas of an object with patterns
#'
#' `with_pattern()` returns a modified version of its input with each area it paints with a `fill` also filled with a pattern.
#'
#' `with_pattern()` returns a modified version of the object `x` with each area it paints with its `fill` (see [area_boundaries()]) also filled with a pattern.
#' This package provides its methods for grid grobs and (plain) lists of objects
#' (another package may add a method for its own class of object).
#' A list is returned with each of its elements patterned separately by `with_pattern()`
#' (with the same arguments) so each must have a `with_pattern()` method of its own
#' (`NULL`, which e.g. a list of `{ggplot2}` components may contain, is returned as it is).
#' Each grob with such areas (by default a [grid::polygonGrob()], [grid::rectGrob()], [grid::pathGrob()],
#' [grid::circleGrob()], [grid::roundrectGrob()], (closed) [grid::xsplineGrob()],
#' [grid::fillStrokeGrob()], or [grid::fillGrob()], see the `leaves` argument)
#' is replaced in place by a `gTree` (keeping its `name` and `vp`)
#' drawing each area's fill, its pattern (made by [as.patternGrob()]), and its border.
#'
#' `layers = "area"` (the default) keeps overlapping shapes in their original order
#' while `layers = "grob"` uses fewer grobs and gives the same output
#' unless the areas overlap or have borders of differing colours or widths
#' (a grob with a single shape or whose `fill` is a [grid::pattern()] relative to all its shapes
#' is always layered this way).
#' A `gTree` (or `gList`) is walked recursively
#' while a grob without areas (e.g. lines or text) is returned unchanged.
#'
#' By default the filled symbols of a [grid::pointsGrob()] within a `gTree` or `gList` aren't patterned
#' (e.g. the outliers of a `{ggplot2}` boxplot) unless `"points"` is added to `leaves`
#' but a [grid::pointsGrob()] given as `x` itself is (one pattern per filled symbol).
#' Areas other than those of a [grid::polygonGrob()], [grid::pathGrob()], or [grid::rectGrob()]
#' are measured by [grid::grobCoords()]
#' so patterning them requires R (>= 4.2.0).
#'
#' A `pool` of several areas of the same grob is filled by one pattern
#' whose boundary is their union (each path keeping its holes)
#' whether or not the areas touch
#' e.g. so a gradient or image spans the polygons of each row of a `{sf}` MULTIPOLYGON geometry
#' (which [sf::st_as_grob()] draws as one path per polygon)
#' or (`pool = TRUE`) all the rectangles of a [grid::rectGrob()].
#'
#' The pattern grobs don't inherit the `col`, `fill`, etc. of the ancestors of `x`
#' (e.g. of a legend key), only their `alpha`.
#' `with_pattern()` splits the shapes a grob has when it is called
#' so a grob which only builds them when drawn
#' (with a [grid::makeContext()] or [grid::makeContent()] method, e.g. the dot stack of a `{ggplot2}` dotplot)
#' has no areas unless `delay = TRUE`:
#' the result is then a `gTree` which forces the grob with [grid::forceGrob()] when it is drawn
#' (in the viewport it is drawn in) and fills the areas it has then
#' (so an error about their number is raised then too).
#' @param x An object with filled areas such as a grid grob, a [grid::gList()],
#'          or a list of such objects.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> The `pattern` name (`"stripe"` by default,
#'            see [patternGrob()]; `NA` leaves an area as it is) and the pattern parameters,
#'            each either of length one (for every area)
#'            or with one value per area of `x` (in the order of `area_boundaries(x)`)
#'            or per `pool` (one per grob for `pool = TRUE` or in the order of `unique(pool)`).
#'            A list or data frame of them can be spliced in with `!!!`
#'            e.g. `with_pattern(x, !!!params)`.
#'            A multi-valued parameter of a single area must be wrapped in a list
#'            (e.g. `fill = list(c("red", "blue"))` for alternating stripes)
#'            while a [grid::pattern()] fill counts as one value.
#'            [patternGrob()]'s `y`, `id`, `name`, `gp`, `vp`, `boundary`, `default.units`,
#'            and `draw` can't be given:
#'            each area's pattern grob takes its boundary, name, graphical parameters,
#'            and viewport from its area.
#' @param pool Which areas of `x` are filled by the same pattern:
#'             `FALSE` (each area by its own), `TRUE` (all the areas of each grob together),
#'             or one (non-logical) label per area (in the order of `area_boundaries(x)`)
#'             pooling the areas with the same label,
#'             which must be areas of the same grob.
#' @param layers Either `"area"` to draw the fill, pattern, and border of each area in turn
#'               or `"grob"` to draw the fills of all the areas of a grob, then their patterns,
#'               then their borders.
#' @param delay If `TRUE` the areas of `x` are filled when it is drawn
#'              (after forcing it with [grid::forceGrob()]) rather than now
#'              and the result is a `gTree` (of class `"delayed_pattern"`) drawing them:
#'              for a grob which only builds its shapes when drawn.
#' @param leaves The classes of the (non-`gTree`) grobs within a `gTree` or `gList`
#'               which may have areas (passed to [area_boundaries()]).
#' @param legend Passed to [patternGrob()] (e.g. the numeric zoom of a legend key).
#' @param prefix Passed to [patternGrob()]: the prefix prepended to the names of the pattern parameters
#'               in `...` (e.g. `prefix = ""` for parameters already named `pattern_*`).
#' @section Conditions:
#' The following errors have classes so they can be caught (e.g. by [base::tryCatch()]):
#'
#' \describe{
#' \item{`"gridpattern_area_mismatch"`}{A pattern parameter (or `pool`) has the wrong number of values.
#'   It has the fields `arg` (the name of the parameter or `"pool"`),
#'   `n_expected` (the expected number of values), `n_given` (the number of values given),
#'   and `unit` (what there should be one value per: `"area"`, `"grob"`, or `"pool"`).}
#' \item{`"gridpattern_no_method"`}{`x` (or an element of a list `x`) has no `with_pattern()` method.
#'   It has the field `x_class` (the first class of that object).}
#' \item{`"gridpattern_pool_mismatch"`}{A `pool` has areas of more than one grob.}
#' }
#'
#' With `delay = TRUE` an error about the areas of `x` is raised when the grob is drawn
#' (with the same class and fields).
#' The errors for an unknown or ambiguous `pattern` name are described in [prefer_pattern()].
#' @return For a grid grob a [grid::gTree()] (or a [grid::gList()] if `x` is one)
#'         unless `x` has no fillable areas in which case `x` is returned unchanged
#'         (with `delay = TRUE` always a `gTree`).
#'         For a list a list of the same length (and names) of the patterned elements.
#' @examples
#' if (require("grid", quietly = TRUE)) {
#'   tree <- gTree(children = gList(
#'     rectGrob(x = c(0.25, 0.75), y = 0.3, width = 0.35, height = 0.4, name = "rects",
#'              gp = gpar(fill = c("lightblue", "lightyellow"), col = "black", lwd = 3)),
#'     polygonGrob(x = c(0.3, 0.7, 0.5), y = c(0.6, 0.6, 0.95), name = "triangle",
#'                 gp = gpar(fill = "pink", col = "red", lwd = 3)),
#'     textGrob("text is left alone", y = 0.05, name = "label")
#'   ), name = "tree")
#'   # one value per area (in that order) or one for all
#'   patterned <- with_pattern(tree,
#'                             pattern = c("stripe", "stripe", "crosshatch"),
#'                             fill = c("blue", "orange", "red"), angle = c(45, -45, 0),
#'                             density = 0.4)
#'   grid.newpage()
#'   grid.draw(patterned)
#' }
#' @seealso [area_boundaries()] for the areas of a grob
#'          and [as.patternGrob()] for the pattern grob of a single boundary grob.
#' @export
with_pattern <- function(x, ...) {
	UseMethod("with_pattern")
}

#' @rdname with_pattern
#' @export
with_pattern.gTree <- function(
	x,
	...,
	pool = FALSE,
	layers = c("area", "grob"),
	delay = FALSE,
	leaves = c(
		"polygon",
		"pathgrob",
		"rect",
		"circle",
		"roundrect",
		"xspline",
		"GridFillStroke",
		"GridFill"
	),
	legend = FALSE,
	prefix = "pattern_"
) {
	call <- rlang::current_env()
	dots <- dots_pattern(..., formals = names(formals()), call = call)
	if (check_delay(delay, call)) {
		return(delayed_pattern(
			x,
			dots$pattern,
			dots$params,
			list(pool = pool, layers = layers, leaves = leaves, legend = legend, prefix = prefix),
			call
		))
	}
	walk <- if (inherits(x, "gTree") && has_area_boundaries_method(x)) {
		# (a gTree subclass with its own `area_boundaries()` method is itself the only leaf)
		function(f, rebuild) f(x, list(), list())
	} else {
		function(f, rebuild) walk_leaves(x, leaves, f, rebuild)
	}
	pattern_leaves(
		x,
		walk,
		leaves,
		dots$pattern,
		dots$params,
		pool,
		rlang::arg_match(layers),
		legend,
		prefix,
		call
	)
}

#' @rdname with_pattern
#' @export
with_pattern.gList <- with_pattern.gTree

#' @rdname with_pattern
#' @export
with_pattern.grob <- function(
	x,
	...,
	pool = FALSE,
	layers = c("area", "grob"),
	delay = FALSE,
	legend = FALSE,
	prefix = "pattern_"
) {
	call <- rlang::current_env()
	dots <- dots_pattern(..., formals = names(formals()), call = call)
	if (check_delay(delay, call)) {
		return(delayed_pattern(
			x,
			dots$pattern,
			dots$params,
			list(pool = pool, layers = layers, legend = legend, prefix = prefix),
			call
		))
	}
	# (`x` itself is the only leaf whatever its class)
	pattern_leaves(
		x,
		function(f, rebuild) f(x, list(), list()),
		NULL,
		dots$pattern,
		dots$params,
		pool,
		rlang::arg_match(layers),
		legend,
		prefix,
		call
	)
}

#' @rdname with_pattern
#' @export
with_pattern.list <- function(x, ...) {
	# (`[<-` keeps the attributes of `x` e.g. its names)
	x[] <- lapply(x, function(x) with_pattern(x, ...))
	x
}

#' @rdname with_pattern
#' @export
with_pattern.NULL <- function(x, ...) {
	NULL
}

#' @export
with_pattern.default <- function(x, ...) {
	cls <- class(x)[1L]
	abort(
		c(
			glue("No `with_pattern()` method for an object of class `{cls}`."),
			i = "{gridpattern} provides methods for grid grobs, gLists, and lists of them."
		),
		class = "gridpattern_no_method",
		x_class = cls
	)
}

# `pool` is `TRUE`, `FALSE`, or (non-missing, non-logical) labels (their number is checked later)
check_pool <- function(pool, call) {
	labels <- is.atomic(pool) && !is.logical(pool) && !anyNA(pool)
	if (!(rlang::is_bool(pool) || labels)) {
		abort("`pool` must be `TRUE`, `FALSE`, or one (non-missing) label per area.", call = call)
	}
	invisible(pool)
}

check_delay <- function(delay, call) {
	if (!rlang::is_bool(delay)) {
		abort("`delay` must be `TRUE` or `FALSE`.", call = call)
	}
	delay
}

# The `pattern` name ("stripe" by default) and the pattern parameters (`params`) among the `...`
# of a `with_pattern()` method whose own arguments are `formals`:
# the pattern is given like a parameter (e.g. as the column of a spliced data frame)
# but `with_pattern()` needs it before any pattern grob is made (for its default,
# an `NA` leaving an area as it is, and its checks) so it is split off here.
# This is the one place the names in `...` are checked:
# spliced (`!!!`) arguments never reach the method's own arguments
# and the pattern grobs take their boundaries, names, and viewports from the areas of `x`.
dots_pattern <- function(..., formals, call) {
	params <- rlang::list2(...)
	nms <- names(params) %||% rep_len("", length(params))
	if (!all(nzchar(nms))) {
		abort(
			c(
				"The pattern parameters in `...` must be named.",
				i = "The pattern name is given as `pattern` e.g. `with_pattern(x, pattern = \"stripe\")`."
			),
			call = call
		)
	}
	own <- intersect(nms, setdiff(formals, "..."))
	if (length(own) > 0L) {
		abort(
			c(
				glue("`{own[1L]}` can't be spliced in with `!!!`."),
				i = glue("Give it as an argument of `with_pattern()` e.g. `{own[1L]} = ...`.")
			),
			call = call
		)
	}
	if ("leaves" %in% nms) {
		abort(
			"`leaves` can only be given to `with_pattern()` if `x` is a gTree or gList.",
			call = call
		)
	}
	taken <- intersect(nms, c("y", "id", "name", "gp", "vp", "boundary", "default.units", "draw"))
	if (length(taken) > 0L) {
		abort(
			c(
				glue("`{taken[1L]}` can't be given to `with_pattern()`."),
				i = "The pattern grobs take their boundaries, names, and viewports from the areas of `x`."
			),
			call = call
		)
	}
	dup <- nms[duplicated(nms)]
	if (length(dup) > 0L) {
		abort(glue("`{dup[1L]}` can't be given more than once."), call = call)
	}
	pattern <- params[["pattern"]] %||% "stripe"
	params[["pattern"]] <- NULL
	list(pattern = pattern, params = params)
}

# A gTree (keeping the name and attributes of `x`) filling the areas `x` has when it is drawn
# (`delay = TRUE`): its `makeContent()` method forces `x` (in the viewport it is drawn in,
# see `grid::forceGrob()`) and patterns the forced grob with the `pattern`,
# pattern parameters (`params`), and other arguments (`args`) of `with_pattern()`.
# The checks which don't depend on the number of areas are made now
# (errors while drawing leave the graphics device locked).
delayed_pattern <- function(x, pattern, params, args, call) {
	area_state(pattern, params, FALSE, list(), call)
	args$layers <- rlang::arg_match0(
		args$layers,
		c("area", "grob"),
		arg_nm = "layers",
		error_call = call
	)
	legend_scale(args$legend)
	check_pool(args$pool, call)
	wrapper <- gTree(
		grob = x,
		args = c(list(pattern = pattern), params, args),
		name = x$name,
		cl = "delayed_pattern"
	)
	keep_attributes(wrapper, x)
}

#' @export
makeContent.delayed_pattern <- function(x) {
	forced <- force_grob(x$grob)
	patterned <- rlang::try_fetch(
		# (`quote`: the stored arguments are values, not expressions to evaluate)
		do.call("with_pattern", c(list(forced), x$args), quote = TRUE),
		# (the call made by `do.call()` has the whole forced grob inlined)
		error = function(cnd) {
			cnd$call <- quote(with_pattern())
			rlang::cnd_signal(cnd)
		}
	)
	setChildren(x, gList(patterned))
}

# `x` (a grob or gList) forced in the current viewport (see `grid::forceGrob()`)
# without the `.ORIGINAL` copies of the unforced grobs `forceGrob()` keeps for `grid::grid.revert()`
# (the shapes, layers, and boundaries split from the forced grobs would each carry one)
force_grob <- function(x) {
	if (inherits(x, "gList")) {
		return(as_gList(lapply(unclass(x), force_grob)))
	}
	forced <- forceGrob(x)
	if (!inherits(x, "gTree") && inherits(forced, "gTree")) {
		# (`forceGrob()`'s grob method doesn't force the children of a gTree
		# which a `makeContent()` method returned: its gTree method does)
		forced <- forceGrob(forced)
		class(forced) <- unique(class(forced))
	}
	drop_originals(forced)
}

drop_originals <- function(grob) {
	grob$.ORIGINAL <- NULL
	if (inherits(grob, "gTree") && length(grob$children) > 0L) {
		# (`setChildren()` names the children again)
		grob <- setChildren(grob, as_gList(lapply(grob$children, drop_originals)))
	}
	grob
}

# `x` with each of its leaves with areas patterned: `walk(f, rebuild)` applies `f()` to each leaf
# (see `walk_leaves()`), first to split them (see `leaf_split()`) and then to replace them.
pattern_leaves <- function(x, walk, leaves, pattern, params, pool, layers, legend, prefix, call) {
	splits <- list()
	walk(
		function(leaf, ...) {
			splits[[length(splits) + 1L]] <<- leaf_split(leaf, leaves)
			leaf
		},
		rebuild = FALSE
	)
	state <- area_state(pattern, params, pool, splits, call)
	if (is.null(state)) {
		return(x)
	}
	state$layers <- layers
	state$legend <- legend
	state$prefix <- prefix
	walk(function(leaf, ...) pattern_leaf(leaf, state), rebuild = TRUE)
}

# The state (an environment) of the walk replacing the leaves (split into `splits`) of `x`:
# the `params` of each pattern
# (one list per group of areas holding its `pattern` name and the (`...`) pattern parameters),
# the (integer) `group` of each area numbered by its first area, the `splits` and the index `i`
# of the next one, the number of areas (`offset`) and groups (`k`) consumed so far,
# and the `call` errors are reported for (or `NULL` if there are no areas).
area_state <- function(pattern, params, pool, splits, call) {
	n <- sum(vapply(splits, function(s) length(s$boundaries), integer(1L)))
	if (is.logical(pattern) && length(pattern) > 0L && all(is.na(pattern))) {
		pattern <- rep_len(NA_character_, length(pattern))
	}
	if (!is.character(pattern) || length(pattern) == 0L) {
		abort(
			c(
				"`pattern` must be a character vector of pattern names.",
				i = "`NA` leaves an area as it is."
			),
			call = call
		)
	}
	check_pool(pool, call)
	if (isFALSE(pool)) {
		group <- seq_len(n)
		unit <- "area"
	} else if (isTRUE(pool)) {
		# (the areas of each grob)
		counts <- vapply(splits, function(s) length(s$boundaries), integer(1L))
		group <- rep.int(seq_along(splits), counts)
		group <- match(group, unique(group))
		unit <- "grob"
	} else {
		if (length(pool) != n) {
			abort(
				glue("`pool` must have one label per area ({n}) but has length {length(pool)}."),
				class = "gridpattern_area_mismatch",
				arg = "pool",
				n_expected = n,
				n_given = length(pool),
				unit = "area",
				call = call
			)
		}
		group <- match(pool, unique(pool))
		unit <- "pool"
	}
	if (n == 0L) {
		return(NULL)
	}
	m <- max(group)
	params <- c(list(pattern = pattern), params)
	params <- Map(
		function(p, nm) {
			if (is.null(p) || is_pattern(p)) {
				# (a `grid::pattern()` fill is one value)
				p <- list(p)
			} else if (!is.list(p)) {
				p <- as.list(p)
			}
			if (!(length(p) %in% c(1L, m))) {
				abort(
					glue(
						"`{nm}` must have length one or one value per {unit} ({m}) but has length {length(p)}."
					),
					class = "gridpattern_area_mismatch",
					arg = nm,
					n_expected = m,
					n_given = length(p),
					unit = unit,
					call = call
				)
			}
			rep_len(p, m)
		},
		params,
		names(params)
	)
	params <- lapply(seq_len(m), function(i) lapply(params, `[[`, i))
	state <- new.env(parent = emptyenv())
	state$params <- params
	state$group <- group
	state$splits <- splits
	state$i <- 1L
	state$offset <- 0L
	state$k <- 0L
	state$call <- call
	state
}

# the patterned leaf `grob` (if it has areas) whose areas take the next groups of the `state`
# (an area or group whose `pattern` is `NA` is left as it is)
pattern_leaf <- function(grob, state) {
	split <- state$splits[[state$i]]
	state$i <- state$i + 1L
	n <- length(split$boundaries)
	if (n == 0L) {
		return(grob)
	}
	boundaries <- unclass(split$boundaries)
	group <- state$group[state$offset + seq_len(n)]
	state$offset <- state$offset + n
	groups <- unique(group)
	# (groups are numbered by their first area so an earlier grob's are at most `k`
	# and this one's are the next ones)
	if (any(groups <= state$k)) {
		abort(
			"The areas of a `pool` must all be areas of the same grob.",
			class = "gridpattern_pool_mismatch",
			call = state$call
		)
	}
	state$k <- max(groups)
	params <- state$params[groups]
	kept <- which(!vapply(params, function(p) is.na(p$pattern), logical(1L)))
	if (length(kept) == 0L) {
		return(grob)
	}
	merged <- lapply(kept, function(j) {
		merge_shapes(boundaries[group == groups[j]], call = state$call)
	})
	# (`NULL` for a group left as it is)
	patterns <- vector("list", length(groups))
	patterns[kept] <- area_patterns(merged, params[kept], state$legend, state$prefix, kept)
	if (state$layers == "area") {
		area_group <- match(group, groups)
		area_group[!(area_group %in% kept)] <- NA_integer_
		area_layered_grob(grob, split$shapes, patterns, area_group)
	} else {
		grob_layered_grob(grob, patterns)
	}
}

# grid's top-level graphical parameters so a pattern's content doesn't inherit those of its ancestors
# (e.g. a {ggplot2} legend key puts its `gp` on the parent `gTree`)
# except `alpha` which can't be reset (a grob's alpha multiplies its ancestors').
# Only its content (see `makeContent.pattern()`): its boundary is measured with the inherited ones
# (e.g. a `fontsize` for "lines" units).
NEUTRAL_GP <- gpar(
	col = "black",
	fill = "transparent",
	lty = "solid",
	lwd = 1,
	lex = 1,
	cex = 1,
	fontsize = 12,
	fontface = "plain",
	fontfamily = "",
	lineheight = 1.2,
	lineend = "round",
	linejoin = "round",
	linemitre = 10
)

# `grob` painting only its fill
fill_only <- function(grob) {
	if (inherits(grob, FILLED_PATHS)) {
		return(fill_only_path(grob))
	}
	gp <- grob$gp %||% gpar()
	gp$col <- NA
	gp$lwd <- 0
	grob$gp <- gp
	grob
}

# `grob` painting only its border
border_only <- function(grob) {
	gp <- grob$gp %||% gpar()
	gp$fill <- NA
	grob$gp <- gp
	grob
}

# `grob` as a layer named `name` of its replacement (whose wrapper takes its viewport)
# (assigned directly: neither change needs `editGrob()`'s validation)
as_layer <- function(grob, name) {
	grob$vp <- NULL
	grob$name <- name
	grob
}

# The pattern grob (named "area.k" for the `k`th group, `index`) of each of the (merged)
# `boundaries` of a grob's areas (taking their `params`):
# its content is drawn with grid's default graphical parameters (see `NEUTRAL_GP`)
# and the area's own `alpha` (as are its fill and border).
area_patterns <- function(boundaries, params, legend, prefix, index = seq_along(boundaries)) {
	lapply(seq_along(boundaries), function(i) {
		# (the wrapper below takes the grob's viewport)
		boundary <- boundaries[[i]]
		boundary$vp <- NULL
		args <- c(
			list(boundary, legend = legend, prefix = prefix, name = paste0("area.", index[i])),
			params[[i]]
		)
		pattern <- do.call(as.patternGrob, args)
		content_gp <- NEUTRAL_GP
		alpha <- boundary$gp$alpha
		if (length(alpha) > 0L) {
			# (a merged group's first shape's)
			content_gp$alpha <- alpha[1L]
		}
		pattern$content_gp <- content_gp
		pattern
	})
}

# the layer of the pattern grobs (`NULL` for a group left as it is)
pattern_layer <- function(patterns) {
	gTree(children = as_gList(Filter(Negate(is.null), patterns)), name = "pattern")
}

# a grob with areas replaced by its fill / `patterns` / border layers (each drawn for all its areas)
grob_layered_grob <- function(grob, patterns) {
	children <- gList(
		as_layer(fill_only(grob), "fill"),
		pattern_layer(patterns),
		as_layer(border_only(grob), "border")
	)
	layered_wrapper(grob, children)
}

# A grob with areas (split into its `shapes`, see `grob_shapes()`) replaced by
# the fill / pattern / border layers of each area (or group of areas)
# in turn (in a gTree named "area.i" for the area's `i`th pattern) and its other shapes (named
# "shape.j" for its `j`th shape) so overlapping shapes are drawn in their original order.
# A group's areas are drawn together where its first area is
# while an area left as it is (an `NA` `area_group`) is drawn like a shape without an area.
# A grob that can't be split into its shapes, has only one, or whose fill is a grid pattern relative
# to all its shapes (e.g. a gradient spanning them) is layered by `grob_layered_grob()` instead.
area_layered_grob <- function(grob, shapes, patterns, area_group) {
	if (
		is.null(shapes) ||
			has_grouped_pattern_fill(grob) ||
			length(shapes$grobs) < 2L
	) {
		return(grob_layered_grob(grob, patterns))
	}
	area_shape <- which(shapes$area)
	# the group of each shape (`NA` if it isn't an area) and the shapes of each group
	shape_group <- rep_len(NA_integer_, length(shapes$grobs))
	shape_group[area_shape] <- area_group
	# (an empty element for a group left as it is)
	group_shapes <- split(area_shape, factor(area_group, levels = seq_along(patterns)))
	layer <- function(f, members, name) {
		if (length(members) == 1L) {
			return(as_layer(f(shapes$grobs[[members]]), name))
		}
		# (the shapes of a group are named "fill.k" / "border.k": siblings need distinct names)
		grobs <- lapply(seq_along(members), function(k) {
			as_layer(f(shapes$grobs[[members[k]]]), paste0(name, ".", k))
		})
		gTree(children = as_gList(grobs), name = name)
	}
	children <- list()
	for (j in seq_along(shapes$grobs)) {
		g <- shape_group[j]
		if (is.na(g)) {
			children[[length(children) + 1L]] <- as_layer(shapes$grobs[[j]], paste0("shape.", j))
			next
		}
		members <- group_shapes[[g]]
		if (j != members[1L]) {
			next
		}
		children[[length(children) + 1L]] <- gTree(
			children = gList(
				layer(fill_only, members, "fill"),
				pattern_layer(patterns[g]),
				layer(border_only, members, "border")
			),
			name = paste0("area.", g)
		)
	}
	layered_wrapper(grob, as_gList(children))
}

# a gTree of the `children` replacing `grob` (keeping its name, viewport, and attributes)
layered_wrapper <- function(grob, children) {
	keep_attributes(gTree(children = children, name = grob$name, vp = grob$vp), grob)
}

# `wrapper` with the attributes of the `grob` it replaces
# (e.g. the `width` / `height` of a {ggplot2} legend key)
keep_attributes <- function(wrapper, grob) {
	for (a in setdiff(names(attributes(grob)), c("names", "class"))) {
		attr(wrapper, a) <- attr(grob, a)
	}
	wrapper
}

# whether the `fill` of `grob` is (or has) a grid pattern relative to all its shapes
# (`group = TRUE`, the only behaviour in R 4.1) so its shapes can't be filled separately
has_grouped_pattern_fill <- function(grob) {
	fill <- grob$gp$fill
	patterns <- if (is_pattern(fill)) {
		list(fill)
	} else if (is_pattern_list(fill)) {
		fill
	}
	any(vapply(patterns, function(p) !isFALSE(p$group), logical(1L)))
}
