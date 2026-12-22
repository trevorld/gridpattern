# errors thrown by pattern functions while drawing leave the graphics device locked
# (and open a default device if none is open) so check them with `makeContent()` instead
expect_pattern_error <- function(grob, ...) {
	local_temp_dev(function() grDevices::pdf(NULL))
	expect_error(makeContent(grob), ...)
}

# the grob a `pattern` draws (within the unit square) in the current viewport
# (a numeric `legend` key computes its pattern within its own zoomed viewport)
pattern_content_grob <- function(pattern, ...) {
	grob <- grid.pattern(c(0, 1, 1, 0), c(0, 0, 1, 1), pattern = pattern, draw = FALSE, ...)
	grob_content(grob)
}
# the grob a pattern `grob` draws in the current viewport
grob_content <- function(grob) {
	content <- makeContent(grob)$children[[1L]]
	if (inherits(content, "pattern_legend")) {
		pushViewport(content$vp)
		content <- makeContent(content)$children[[1L]]
		popViewport()
	}
	expect_no_error(grid.draw(grob))
	content
}
# whether a grob draws nothing i.e. it is a null grob or a `gTree()` of such grobs
draws_nothing <- function(grob) {
	inherits(grob, "null") ||
		(inherits(grob, "gTree") && all(vapply(grob$children, draws_nothing, logical(1L))))
}

context("geometry")
test_that("geometry helpers work as expected", {
	xy <- rotate_xy(c(0, 1), c(0, 1), 90)
	expect_equal(xy$x, c(1, 0))
	expect_equal(xy$y, c(0, 1))
})
test_that("`pattern_units` can't be \"npc\", \"native\", nor \"null\"", {
	for (units in c("npc", "native", "null")) {
		msg <- sprintf('`pattern_units` can\'t be "%s"', units)
		expect_error(patternGrob("stripe", units = units), msg)
		expect_error(patternGrob("stripe", pattern_units = units, prefix = ""), msg)
		# also checked when drawn (e.g. if edited after creation)
		grob <- editGrob(patternGrob("stripe"), args = list(pattern_units = units))
		expect_pattern_error(grob, msg)
		grob <- editGrob(patternGrob("wave", legend = 2), args = list(pattern_units = units))
		expect_pattern_error(grob, msg)
		expect_error(patternGrob("image", units = units), msg)
	}
})
test_that("geometry patterns work as expected", {
	png_file <- withr::local_tempfile(fileext = ".png")
	with_temp_dev(function() grDevices::png(png_file), {
		expect_error(grid.pattern_crosshatch(x, y, density = 1.1))
		expect_error(grid.pattern_stripe(x, y, density = 1.1))
	})

	skip_if_not_installed("vdiffr")
	skip_on_ci()

	vdiffr::expect_doppelganger("default", grid.pattern)

	x <- 0.5 + 0.5 * cos(seq(2 * pi / 4, by = 2 * pi / 6, length.out = 6))
	y <- 0.5 + 0.5 * sin(seq(2 * pi / 4, by = 2 * pi / 6, length.out = 6))
	vdiffr::expect_doppelganger("circle", function() {
		grid.pattern_circle(x, y, color = "blue", fill = "yellow", size = 2, density = 0.5)
	})

	vdiffr::expect_doppelganger("crosshatch", function() {
		grid.pattern_crosshatch(
			x,
			y,
			color = "black",
			fill = "blue",
			fill2 = "yellow",
			density = 0.5
		)
	})

	vdiffr::expect_doppelganger("fill", function() {
		grid.pattern_fill(x, y, fill = "blue", alpha = 0.5)
	})

	vdiffr::expect_doppelganger("none", function() {
		grid.pattern_none(x, y)
	})

	expect_error(assert_rp_shape(1), "Unknown shape 1")
	expect_null(assert_rp_shape(c("square", "convex4")))
	expect_null(assert_rp_shape(c("star5", "circle", "null")))
	vdiffr::expect_doppelganger("regular_polygon", function() {
		grid.pattern_regular_polygon(
			x,
			y,
			shape = "convex4",
			color = "black",
			fill = "blue",
			density = 0.5
		)
	})

	vdiffr::expect_doppelganger("hexagon", function() {
		grid.pattern_regular_polygon(
			x,
			y,
			color = "transparent",
			fill = c("white", "grey", "black"),
			density = 1.0,
			shape = "convex6",
			grid = "hex"
		)
	})

	vdiffr::expect_doppelganger("square", function() {
		grid.pattern_regular_polygon(
			x,
			y,
			color = "black",
			fill = c("white", "grey"),
			density = 1.0,
			shape = "square"
		)
	})

	vdiffr::expect_doppelganger("eight_sided_star", function() {
		grid.pattern_regular_polygon(
			x,
			y,
			colour = "black",
			fill = c("blue", "yellow"),
			density = 1.0,
			spacing = 0.1,
			shape = "star8"
		)
	})
	vdiffr::expect_doppelganger("stripe", function() {
		grid.pattern_stripe(x, y, color = "black", fill = c("yellow", "blue"), density = 0.5)
	})

	vdiffr::expect_doppelganger("stripe_gpar", function() {
		x <- c(0.1, 0.6, 0.8, 0.3)
		y <- c(0.2, 0.3, 0.8, 0.5)
		grid.pattern("stripe", x, y, gp = gpar(col = "blue", fill = "red", lwd = 2))
	})

	vdiffr::expect_doppelganger("wave_wavy", function() {
		grid.pattern_wave(
			x,
			y,
			colour = "black",
			type = "wavy",
			fill = c("red", "blue"),
			density = 0.4,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15
		)
	})

	vdiffr::expect_doppelganger("wave_indented", function() {
		grid.pattern_wave(
			x,
			y,
			color = "black",
			fill = "yellow",
			type = "indented",
			density = 0.5,
			spacing = 0.15
		)
	})

	vdiffr::expect_doppelganger("wave_sawtooth", function() {
		grid.pattern_wave(
			x,
			y,
			colour = "black",
			type = "sawtoothed",
			fill = c("red", "blue"),
			density = 0.4,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15
		)
	})

	vdiffr::expect_doppelganger("wave_sawtooth_reverse", function() {
		grid.pattern_wave(
			x,
			y,
			colour = "black",
			type = "sawtoothed",
			reverse = TRUE,
			fill = c("red", "blue"),
			density = 0.4,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15
		)
	})

	expect_pattern_error(
		grid.pattern_wave(
			x,
			y,
			type = "embattled",
			fill = c("red", "blue"),
			density = 0.6,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15,
			draw = FALSE
		),
		"overlap"
	)

	vdiffr::expect_doppelganger("wave_embattled", function() {
		grid.pattern_wave(
			x,
			y,
			colour = "black",
			type = "embattled",
			fill = c("red", "blue"),
			density = 0.4,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15
		)
	})

	vdiffr::expect_doppelganger("wave_wavy_stagger", function() {
		grid.pattern_wave(
			x,
			y,
			colour = "black",
			type = "wavy",
			fill = c("red", "blue"),
			density = 0.4,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15,
			stagger = TRUE
		)
	})

	expect_pattern_error(
		grid.pattern_wave(
			x,
			y,
			fill = "yellow",
			type = "indented",
			density = 0.5,
			spacing = 0.15,
			stagger = TRUE,
			draw = FALSE
		),
		"overlap"
	)

	vdiffr::expect_doppelganger("wave_indented_stagger", function() {
		grid.pattern_wave(
			x,
			y,
			color = "black",
			fill = "yellow",
			type = "indented",
			density = 0.3,
			spacing = 0.15,
			amplitude = 0.03,
			stagger = TRUE
		)
	})

	expect_pattern_error(
		grid.pattern_wave(
			x,
			y,
			type = "urdy",
			fill = c("red", "blue"),
			density = 0.6,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15,
			draw = FALSE
		),
		"overlap"
	)

	vdiffr::expect_doppelganger("wave_urdy", function() {
		grid.pattern_wave(
			x,
			y,
			colour = "black",
			type = "urdy",
			fill = c("red", "blue"),
			density = 0.4,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15
		)
	})

	expect_pattern_error(
		grid.pattern_wave(
			x,
			y,
			type = "dovetailed",
			fill = c("red", "blue"),
			density = 0.4,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15,
			draw = FALSE
		),
		"overlap"
	)

	vdiffr::expect_doppelganger("wave_dovetailed", function() {
		grid.pattern_wave(
			x,
			y,
			colour = "black",
			type = "dovetailed",
			fill = c("red", "blue"),
			density = 0.2,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15
		)
	})

	vdiffr::expect_doppelganger("wave_engrailed", function() {
		grid.pattern_wave(
			x,
			y,
			colour = "black",
			type = "engrailed",
			fill = c("red", "blue"),
			density = 0.4,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15
		)
	})

	vdiffr::expect_doppelganger("wave_invected", function() {
		grid.pattern_wave(
			x,
			y,
			colour = "black",
			type = "invected",
			fill = c("red", "blue"),
			density = 0.4,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15
		)
	})

	expect_pattern_error(
		grid.pattern_wave(
			x,
			y,
			type = "nebuly",
			fill = c("red", "blue"),
			density = 0.4,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15,
			draw = FALSE
		),
		"overlap"
	)

	vdiffr::expect_doppelganger("wave_nebuly", function() {
		grid.pattern_wave(
			x,
			y,
			colour = "black",
			type = "nebuly",
			fill = c("red", "blue"),
			density = 0.2,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15
		)
	})

	expect_pattern_error(
		grid.pattern_wave(
			x,
			y,
			type = "potenty",
			fill = c("red", "blue"),
			density = 0.4,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15,
			draw = FALSE
		),
		"overlap"
	)

	vdiffr::expect_doppelganger("wave_potenty", function() {
		grid.pattern_wave(
			x,
			y,
			colour = "black",
			type = "potenty",
			fill = c("red", "blue"),
			density = 0.2,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15
		)
	})

	expect_pattern_error(
		grid.pattern_wave(
			x,
			y,
			type = "embattled_grady",
			fill = c("red", "blue"),
			density = 0.5,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15,
			draw = FALSE
		),
		"overlap"
	)

	vdiffr::expect_doppelganger("wave_embattled_grady", function() {
		grid.pattern_wave(
			x,
			y,
			colour = "black",
			type = "embattled_grady",
			fill = c("red", "blue"),
			density = 0.2,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15
		)
	})

	expect_pattern_error(
		grid.pattern_wave(
			x,
			y,
			type = "raguly",
			fill = c("red", "blue"),
			density = 0.5,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15,
			draw = FALSE
		),
		"overlap"
	)

	vdiffr::expect_doppelganger("wave_raguly", function() {
		grid.pattern_wave(
			x,
			y,
			colour = "black",
			type = "raguly",
			fill = c("red", "blue"),
			density = 0.3,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15
		)
	})

	vdiffr::expect_doppelganger("wave_raguly_reverse", function() {
		grid.pattern_wave(
			x,
			y,
			colour = "black",
			type = "raguly",
			reverse = TRUE,
			fill = c("red", "blue"),
			density = 0.3,
			spacing = 0.15,
			angle = 0,
			amplitude = 0.05,
			frequency = 1 / 0.15
		)
	})

	vdiffr::expect_doppelganger("weave", function() {
		grid.pattern_weave(
			x,
			y,
			color = "black",
			fill = "yellow",
			fill2 = "blue",
			type = "twill",
			density = 0.5
		)
	})

	centroid_dot_pattern <- function(params, boundary_df, aspect_ratio, legend) {
		boundary_sf <- convert_polygon_df_to_polygon_sf(boundary_df)
		centroid <- sf::st_centroid(boundary_sf)
		grid::pointsGrob(
			x = centroid[1],
			y = centroid[2],
			pch = params$pattern_shape,
			size = unit(params$pattern_size, 'char'),
			default.units = "npc",
			gp = grid::gpar(col = update_alpha(params$pattern_fill, params$pattern_alpha))
		)
	}
	withr::local_options(ggpattern_geometry_funcs = list(centroid = centroid_dot_pattern))
	x <- 0.5 + 0.5 * cos(seq(2 * pi / 4, by = 2 * pi / 6, length.out = 6))
	y <- 0.5 + 0.5 * sin(seq(2 * pi / 4, by = 2 * pi / 6, length.out = 6))
	vdiffr::expect_doppelganger("centroid", function() {
		grid.pattern("centroid", x, y, fill = "blue", size = 5)
	})

	x <- c(0, 0, 0.5, 0.5, 0.5, 0.5, 1, 1)
	y <- c(0, 0.5, 0.5, 0, 0.5, 1, 1, 0.5)
	id <- rep(1:2, each = 4L)
	vdiffr::expect_doppelganger("two_id", function() {
		grid.pattern(x = x, y = y, id = id)
	})
})
test_that("multiple stripe fills alternate by stripe and not by clipped piece", {
	local_temp_dev()
	# five squares in a row: a stripe crossing several of them is several pieces but one colour
	# (the stripes of each colour are a child polygon grob) so every square has stripes of both colours
	x0 <- seq(0.1, 0.9, by = 0.2)
	h <- 0.09
	x <- c(rbind(x0 - h, x0 + h, x0 + h, x0 - h))
	y <- rep(c(0.5 - h, 0.5 - h, 0.5 + h, 0.5 + h), 5)
	id <- rep(1:5, each = 4)
	children <- function(stripes) lapply(childNames(stripes), function(nm) getGrob(stripes, nm))
	# which of the five squares each child polygon grob of the stripes has pieces in
	squares_of <- function(stripes) {
		lapply(children(stripes), function(child) {
			x_piece <- tapply(convertX(child$x, "npc", valueOnly = TRUE), child$id, mean)
			sort(unique(findInterval(x_piece, seq(0, 1, by = 0.2))))
		})
	}
	gp_of <- function(stripes, par) vapply(children(stripes), function(child) child$gp[[par]], "")
	grob <- patternGrob(
		"stripe",
		x,
		y,
		id,
		fill = c("red", "blue"),
		colour = c("black", "white"),
		density = 0.5
	)
	stripes <- getGrob(grid.force(grob, draw = FALSE), "stripe", strict = FALSE)
	expect_equal(childNames(stripes), c("stripe.1", "stripe.2"))
	expect_equal(squares_of(stripes), list(1:5, 1:5))
	# the stroke colours (and `linetype` / `linewidth`) cycle with the fills
	expect_equal(gp_of(stripes, "fill"), c("#FF0000FF", "#0000FFFF"))
	expect_equal(gp_of(stripes, "col"), c("#000000FF", "#FFFFFFFF"))

	# each `density` value sizes the stripes of its group (here three times as wide)
	grob <- patternGrob("stripe", fill = c("red", "blue"), density = c(0.2, 0.6), angle = 0)
	stripes <- getGrob(grid.force(grob, draw = FALSE), "stripe", strict = FALSE)
	height_of <- function(child) {
		y <- convertY(child$y, "npc", valueOnly = TRUE)
		median(tapply(y, child$id, function(y) diff(range(y))))
	}
	heights <- vapply(children(stripes), height_of, numeric(1))
	expect_equal(heights[2L] / heights[1L], 3, tolerance = 0.01)

	# a group without a stripe (e.g. in a small legend key) is a null grob
	grob <- patternGrob("stripe", fill = c("red", "blue"), spacing = 2)
	stripes <- getGrob(grid.force(grob, draw = FALSE), "stripe", strict = FALSE)
	expect_s3_class(getGrob(stripes, "stripe.1"), "polygon")
	expect_s3_class(getGrob(stripes, "stripe.2"), "null")

	# the (`fill2`) top hatch of a crosshatch likewise
	grob <- patternGrob(
		"crosshatch",
		x,
		y,
		id,
		fill = "red",
		fill2 = c("yellow", "green"),
		density = 0.3
	)
	forced <- grid.force(grob, draw = FALSE)
	expect_equal(squares_of(getGrob(forced, "top", strict = FALSE)), list(1:5, 1:5))
	expect_equal(childNames(getGrob(forced, "bottom", strict = FALSE)), "bottom.1")

	# and the (`fill2`) warp of a weave (whose covered and uncovered pieces share a colour)
	grob <- patternGrob(
		"weave",
		x,
		y,
		id,
		fill = "red",
		fill2 = c("yellow", "green"),
		density = 0.3
	)
	forced <- grid.force(grob, draw = FALSE)
	expect_equal(squares_of(getGrob(forced, "warp_uncovered", strict = FALSE)), list(1:5, 1:5))
	expect_equal(squares_of(getGrob(forced, "warp_covered", strict = FALSE)), list(1:5, 1:5))
	expect_equal(childNames(getGrob(forced, "weft", strict = FALSE)), "weft.1")
	# (whose covered squares have one size so it needs one `density`)
	grob <- patternGrob("weave", x, y, id, density = c(0.2, 0.5))
	expect_error(grid.force(grob, draw = FALSE), "single `density`")

	# a `grid::pattern()` fill is one group
	grob <- patternGrob("stripe", x, y, id, fill = linearGradient(c("red", "blue")), density = 0.5)
	stripes <- getGrob(grid.force(grob, draw = FALSE), "stripe", strict = FALSE)
	expect_equal(childNames(stripes), "stripe.1")
	expect_s3_class(getGrob(stripes, "stripe.1")$gp$fill, "GridPattern")
})

test_that("multiple wave densities cycle by row", {
	local_temp_dev()
	grob <- patternGrob(
		"wave",
		fill = c("red", "blue"),
		density = c(0.2, 0.6),
		spacing = 0.1,
		angle = 0,
		type = "wavy"
	)
	forced <- grid.force(grob, draw = FALSE)
	expect_equal(childNames(getGrob(forced, "wave", strict = FALSE)), c("wave.1", "wave.2"))
	# the vertical extent of an (unclipped) row is twice the amplitude plus
	# the thickness (`spacing * density`) of its band (a row clipped by the viewport is smaller pieces)
	extent <- function(nm) {
		child <- getGrob(forced, nm, strict = FALSE)
		max(tapply(convertY(child$y, "npc", valueOnly = TRUE), child$id, function(y) {
			diff(range(y))
		}))
	}
	expected <- convertHeight(unit(0.1 * (0.6 - 0.2), "snpc"), "npc", valueOnly = TRUE)
	expect_equal(extent("wave.2") - extent("wave.1"), expected, tolerance = 0.01)
	expect_equal(getGrob(forced, "wave.1", strict = FALSE)$gp$fill, "#FF0000FF")
	expect_equal(getGrob(forced, "wave.2", strict = FALSE)$gp$fill, "#0000FFFF")
	# a density of one is nudged below it while a larger one is an error
	grob <- patternGrob("wave", density = c(0.5, 1), spacing = 0.1)
	expect_no_error(grid.force(grob, draw = FALSE))
	grob <- patternGrob("wave", density = c(0.5, 1.5), spacing = 0.1)
	expect_error(grid.force(grob, draw = FALSE))
})

test_that("stripe_group() puts every `n_par`-th stripe from the centre stripe in a group", {
	grid_xy <- list(x = 1:5, y = c(-2, -1, 0, 1, 2))
	expect_equal(stripe_group(grid_xy, 1L, 1L), grid_xy)
	expect_equal(stripe_group(grid_xy, 1L, 2L)$y, c(-2, 0, 2))
	expect_equal(stripe_group(grid_xy, 2L, 2L)$y, c(-1, 1))
	expect_equal(stripe_group(grid_xy, 1L, 3L)$y, 0)
	expect_equal(stripe_group(grid_xy, 2L, 3L)$y, c(-2, 1))
	expect_equal(stripe_group(grid_xy, 3L, 3L)$y, c(-1, 2))
	# vertical stripes are grouped by `x`
	expect_equal(stripe_group(grid_xy, 2L, 2L, horizontal = FALSE)$x, c(2L, 4L))
	expect_equal(stripe_group(grid_xy, 2L, 2L, horizontal = FALSE)$y, grid_xy$y)
	# a group may have no stripe
	expect_equal(stripe_group(list(y = 0), 2L, 2L)$y, numeric(0))
})

test_that("stripe_params() recycles the stripe parameters to one value per group", {
	params <- list(
		pattern_fill = "red",
		pattern_colour = c("black", "white", "grey"),
		pattern_alpha = NA_real_,
		pattern_linewidth = 1,
		pattern_linetype = 1,
		pattern_density = c(0.2, 1)
	)
	sp <- stripe_params(params)
	expect_equal(sp$n_par, 3L)
	expect_equal(sp$fill, rep("#FF0000FF", 3L))
	expect_equal(sp$density, c(0.2, 1 - 1e-6, 0.2))
	# a `grid::pattern()` fill is one value
	params$pattern_fill <- linearGradient()
	params$pattern_colour <- "black"
	sp <- stripe_params(params)
	expect_equal(sp$n_par, 2L)
	expect_s3_class(sp$fill[[2L]], "GridPattern")
	params$pattern_density <- 1.5
	expect_error(stripe_params(params))
})

test_that("get_xy_grid() bounding box is non-degenerate when spacing exceeds viewport (issue #95)", {
	# In ggpattern legend keys, `pattern_spacing` (after unit conversion) can exceed
	# `vpm$length`. When that happens `x_seq` collapses to `c(0)`, so `x = c(vpm$x)` and
	# `x_min == x_max`, producing a zero-width rectangle that `sf::st_intersection()` silently
	# discards — the pattern disappears entirely.
	params <- complete_params(list(pattern_spacing = 20, pattern_grid = "square")) # spacing already in same units as vpm
	vpm <- list(width = 10, height = 10, length = 10, x = 5, y = 5)

	grid_xy <- get_xy_grid(params, vpm)

	expect_gt(grid_xy$x_max - grid_xy$x_min, 0)
	expect_gt(grid_xy$y_max - grid_xy$y_min, 0)
})
test_that("get_xy_par() selects the grid points of a pattern matrix entry in row-major order (issue #119)", {
	grid_xy <- list(x = c(10, 20, 30), y = c(1, 2, 3, 4))
	m_pat <- matrix(c(1, 2, 1, 2, 1, 2, 1, 2, 1, 2, 1, 2), nrow = 4L, byrow = TRUE) # checkerboard

	expect_equal(
		get_xy_par(grid_xy, 1L, m_pat, "square", 10),
		list(x = c(10, 30, 20, 10, 30, 20), y = c(1, 1, 2, 3, 3, 4))
	)
	expect_equal(
		get_xy_par(grid_xy, 2L, m_pat, "square", 10),
		list(x = c(20, 10, 30, 20, 10, 30), y = c(1, 2, 2, 3, 4, 4))
	)
	# even rows are offset half a spacing to the left
	expect_equal(
		get_xy_par(grid_xy, 1L, m_pat, "hex", 10),
		list(x = c(10, 30, 15, 10, 30, 15), y = c(1, 1, 2, 3, 3, 4))
	)
	# the center row (here row 3, the same odd row the pattern matrices are arranged around)
	# and the row above it aren't offset
	# but the pairs of rows below and above them are offset half a spacing to the left (and so on)
	expect_equal(
		get_xy_par(grid_xy, 1L, m_pat, "elongated_triangle", 10),
		list(x = c(5, 25, 15, 10, 30, 20), y = c(1, 1, 2, 3, 3, 4))
	)
	m_pat1 <- matrix(1, nrow = 9L)
	expect_equal(
		get_xy_par(list(x = 10, y = 1:9), 1L, m_pat1, "elongated_triangle", 10)$x,
		c(10, 10, 5, 5, 10, 10, 5, 5, 10)
	)
	expect_equal(
		get_xy_par(
			list(x = 10, y = 1:5),
			1L,
			m_pat1[1:5, , drop = FALSE],
			"elongated_triangle",
			10
		)$x,
		c(5, 5, 10, 10, 5)
	)
	# restricted to some rows and columns (the offsets still depend on the original row)
	expect_equal(
		get_xy_par(grid_xy, 1L, m_pat, "hex", 10, rows = 2:3, cols = 2:3),
		list(x = c(15, 30), y = c(2, 3))
	)
	# an entry that never occurs
	expect_equal(get_xy_par(grid_xy, 3L, m_pat, "square", 10), list(x = numeric(0), y = numeric(0)))
	expect_equal(get_xy_par(grid_xy, 3L, m_pat, "hex", 10), list(x = numeric(0), y = numeric(0)))
})
test_that("get_pattern_matrix() centers hex pattern types on the center row of a square grid", {
	# the center row of a "square" grid may be an even row (unlike those of the other grids)
	for (nrow in c(5L, 7L, 9L, 11L, 21L, 23L)) {
		grid_xy <- list(x = seq_len(9L), y = seq_len(nrow))
		i <- nrow %/% 2L + 1L
		for (case in list(
			list("hex", 3L),
			list("hex2", 4L),
			list("hex3", 7L),
			list("hex_skew", 5L)
		)) {
			m <- get_pattern_matrix(case[[1L]], case[[2L]], grid_xy, case[[2L]], "square")
			expect_s3_class(m, "pattern_hex")
			expect_identical(dim(m), c(nrow, 9L))
			ref <- get_pattern_matrix(
				case[[1L]],
				case[[2L]],
				list(x = 1:9, y = 1:41),
				case[[2L]],
				"square"
			)
			expect_identical(
				unclass(m)[i + -2:2, 5L + -2:2],
				unclass(ref)[21L + -2:2, 5L + -2:2],
				info = paste(case[[1L]], nrow)
			)
			expect_identical(m[i, 5L], 1L, info = paste(case[[1L]], nrow))
		}
	}
})
test_that("get_xy_par_within() keeps the rotated grid points within a bounding box (issue #119)", {
	vpm <- list(x = 50, y = 50, length = 100)
	grid_xy <- list(x = seq(-50, 150, by = 10), y = seq(-50, 150, by = 10))
	m_pat <- matrix(1L, nrow = length(grid_xy$y), ncol = length(grid_xy$x))
	# the brute force equivalent: select, rotate, and filter all the grid points
	within_all <- function(grid, angle, bbox) {
		xy <- get_xy_par(grid_xy, 1L, m_pat, grid, 10)
		filter_xy_bbox(rotate_xy(xy$x, xy$y, angle, vpm$x, vpm$y), bbox)
	}
	bbox <- boundary_bbox(create_polygon_df(c(40, 60, 60, 40), c(0, 0, 100, 100)), margin = 5)
	for (grid in c("square", "hex", "elongated_triangle")) {
		for (angle in c(0, 30, 90, 135)) {
			expect_equal(
				get_xy_par_within(grid_xy, 1L, m_pat, grid, 10, angle, vpm, bbox),
				within_all(grid, angle, bbox)
			)
		}
	}
	# (`rotate_xy()` goes through polar coordinates so even a zero rotation isn't exact)
	xy <- get_xy_par_within(grid_xy, 1L, m_pat, "square", 10, 0, vpm, bbox)
	expect_equal(sort(unique(round(xy$x, 6))), c(40, 50, 60))
	expect_length(xy$y, 3L * 11L)
	# nothing within an `NA` bounding box
	bbox_na <- boundary_bbox(create_polygon_df(c(0, NA, 1), c(0, 0, 1)))
	expect_equal(
		get_xy_par_within(grid_xy, 1L, m_pat, "square", 10, 0, vpm, bbox_na),
		list(x = numeric(0), y = numeric(0))
	)
})
test_that("filter_xy_bbox() keeps the points within the (expanded) boundary bounding box", {
	boundary_df <- create_polygon_df(c(0, 1, 1, 0), c(0, 0, 1, 1))
	expect_equal(boundary_bbox(boundary_df), c(xmin = 0, xmax = 1, ymin = 0, ymax = 1))
	expect_equal(
		boundary_bbox(boundary_df, margin = 0.5),
		c(xmin = -0.5, xmax = 1.5, ymin = -0.5, ymax = 1.5)
	)

	xy <- list(x = c(0.5, 2, -1, 0), y = c(0.5, 0.5, 0.5, 1))
	expect_equal(filter_xy_bbox(xy, boundary_bbox(boundary_df)), list(x = c(0.5, 0), y = c(0.5, 1)))
	expect_equal(filter_xy_bbox(xy, boundary_bbox(boundary_df, margin = 1)), xy)
	# a boundary with a missing coordinate has an `NA` bounding box (on that axis): keep nothing
	bbox_na <- boundary_bbox(create_polygon_df(c(0, NA, 1), c(0, 0, 1)))
	expect_equal(bbox_na, c(xmin = NA_real_, xmax = NA_real_, ymin = 0, ymax = 1))
	expect_equal(filter_xy_bbox(xy, bbox_na), list(x = numeric(0), y = numeric(0)))
})
test_that("tile_xy_polygon() centres a polygon on each point", {
	triangle <- list(x = c(0, 1, 0), y = c(0, 0, 1))
	expect_equal(
		tile_xy_polygon(c(10, 20), c(1, 2), triangle),
		list(x = c(10, 11, 10, 20, 21, 20), y = c(1, 1, 2, 2, 2, 3), id = c(1L, 1L, 1L, 2L, 2L, 2L))
	)
	expect_equal(
		tile_xy_polygon(numeric(0), numeric(0), triangle),
		list(x = numeric(0), y = numeric(0), id = integer(0))
	)
	rings <- xy_rings(c(10, 20), c(1, 2), list(x = c(0, 1, 0, 0), y = c(0, 0, 1, 0)))
	expect_length(rings, 2L)
	expect_equal(rings[[2L]][[1L]], cbind(c(20, 21, 20, 20), c(2, 2, 3, 2)))
})
test_that("glyph_radius() bounds the extent of a text glyph from its centre", {
	local_temp_dev()
	gp <- gpar(fontsize = 12)
	r <- glyph_radius("X", gp)
	w <- convertWidth(grobWidth(textGrob("X", gp = gp)), "bigpts", valueOnly = TRUE)
	expect_gt(r, w / 2)
	expect_gt(glyph_radius("XX", gp), r)
	expect_gt(glyph_radius("X", gpar(fontsize = 24)), r)
})
test_that("patterns draw nothing instead of erroring in a viewport thinner than a device pixel (issue #119)", {
	# e.g. a ggplot2 panel squeezed to nothing by a wide legend on a small device:
	# the default "snpc" spacing is then tiny (a huge grid) or non-positive (a `seq()` error)
	local_temp_dev() # `pdf(NULL)` so a device pixel is one bigpt
	patterns <- c(
		"circle",
		"crosshatch",
		"hatch",
		"line",
		"pch",
		"plasma",
		"polygon_tiling",
		"regular_polygon",
		"rose",
		"stripe",
		"text",
		"wave",
		"weave"
	)
	expect_null_patterns <- function(width, height, ...) {
		pushViewport(viewport(width = width, height = height))
		on.exit(popViewport())
		for (pattern in patterns) {
			expect_s3_class(pattern_content_grob(pattern, ...), "null")
		}
	}
	# (nor is anything drawn in a mirrored viewport i.e. a negative width / height)
	for (thin in c(0.5, 0, -0.5, -5)) {
		expect_null_patterns(unit(thin, "bigpts"), unit(2, "in"))
		expect_null_patterns(unit(2, "in"), unit(thin, "bigpts"))
	}
	expect_null_patterns(unit(-2, "in"), unit(1, "in"))
	# a numeric legend key is drawn in a viewport zoomed `legend` times (which is also degenerate)
	expect_null_patterns(unit(0, "bigpts"), unit(2, "in"), legend = 2)
	expect_null_patterns(unit(-2, "in"), unit(0.25, "bigpts"), legend = 2)
	# (but not if only the key is thinner than a pixel)
	pushViewport(viewport(width = unit(0.6, "bigpts"), height = unit(2, "in")))
	expect_false(draws_nothing(pattern_content_grob("stripe", legend = 3)))
	expect_true(draws_nothing(pattern_content_grob("stripe", legend = 1)))
	popViewport()
})
test_that("absolute pattern boundaries draw in zero-size viewports (issue #132)", {
	skip_if(getRversion() < "4.2.0") # filling "roundrect", "circle", and "text" grobs
	local_temp_dev()
	x <- unit(c(-1, 1, 1, -1), "cm")
	y <- unit(c(-0.5, -0.5, 0.5, 0.5), "cm")
	w <- unit(2, "cm")
	h <- unit(1, "cm")
	grobs <- list(
		patternGrob("stripe", x, y),
		patternGrob("stripe", x, y, legend = 2),
		as.patternGrob(polygonGrob(x, y), "stripe"),
		as.patternGrob(rectGrob(width = w, height = h), "stripe"),
		as.patternGrob(roundrectGrob(width = w, height = h), "stripe"),
		as.patternGrob(circleGrob(r = h), "stripe"),
		as.patternGrob(pathGrob(x, y), "stripe")
	)
	# Include a boundary that requires a mask and coordinates with no absolute extent.
	masked <- as.patternGrob(textGrob("hello"), "stripe", use_R4.1_masks = FALSE)
	relative <- patternGrob("stripe", c(0, 1, 1, 0), c(0, 0, 1, 1))
	box <- roundrectGrob(width = w, height = h, gp = gpar(fill = "white"))
	sizes <- list(unit(0, "cm"), unit(-0.5, "bigpts"), unit(0.25, "bigpts"), unit(2, "in"))
	for (width in sizes) {
		for (height in sizes) {
			size <- min(convertUnit(unit.c(width, height), "in", valueOnly = TRUE))
			degenerate <- size < 1 / device_res()
			absolute_empty <- degenerate && size != 0
			pushViewport(viewport(width = width, height = height))
			for (grob in grobs) {
				expect_equal(inherits(grob_content(grob), "null"), absolute_empty)
			}
			expect_equal(inherits(grob_content(masked), "null"), absolute_empty)
			expect_equal(draws_nothing(grob_content(relative)), degenerate)
			if (degenerate) {
				expect_no_error(grid.draw(with_pattern(box, pattern = "stripe")))
				expect_no_error(grid.draw(with_pattern(box, pattern = "stripe", delay = TRUE)))
			}
			popViewport()
		}
	}
})
test_that("a rotated zero-size viewport preserves an offset roundrect boundary", {
	skip_if(getRversion() < "4.2.0")
	local_temp_dev()
	pushViewport(viewport(width = unit(0, "cm"), height = unit(0, "cm"), angle = 30))
	on.exit(popViewport())
	box <- roundrectGrob(
		x = unit(4, "mm"),
		y = unit(1, "mm"),
		width = unit(20, "mm"),
		height = unit(10, "mm")
	)
	content <- grob_content(as.patternGrob(box, "stripe"))
	expect_false(draws_nothing(content))
	expect_equal(convertX(content$vp$x, "mm", valueOnly = TRUE), -6)
	expect_equal(convertY(content$vp$y, "mm", valueOnly = TRUE), -4)
	expect_equal(convertWidth(content$vp$width, "mm", valueOnly = TRUE), 20)
	expect_equal(convertHeight(content$vp$height, "mm", valueOnly = TRUE), 10)
})
test_that("regular polygons draw in a boundary too narrow for any interior polygon", {
	# (no interior points: `sf::st_intersection()` returns an empty geometry collection)
	local_temp_dev()
	x <- c(0.46, 0.49, 0.49, 0.46)
	expect_false(draws_nothing(pattern_content_grob(
		"regular_polygon",
		shape = "convex4",
		spacing = 0.05
	)))
	grob <- grid.pattern_regular_polygon(
		x,
		c(0.46, 0.46, 0.49, 0.49),
		shape = "convex4",
		spacing = 0.05,
		draw = FALSE
	)
	expect_no_error(makeContent(grob))
	grob <- grid.pattern_polygon_tiling(x, c(0, 0, 1, 1), spacing = 0.05, draw = FALSE)
	expect_no_error(makeContent(grob))
})
test_that("the \"cendree\" hatch draws nothing (quietly) for a boundary outside the viewport", {
	local_temp_dev()
	grob <- grid.pattern_hatch(c(3, 4, 4, 3), c(0, 0, 1, 1), type = "cendree", draw = FALSE)
	expect_no_warning(content <- makeContent(grob)$children[[1L]])
	expect_s3_class(content, "null")
	# or with a missing coordinate
	grob <- grid.pattern_hatch(c(0, NA, 1, 0), c(0, 0, 1, 1), type = "cendree", draw = FALSE)
	expect_no_warning(content <- makeContent(grob)$children[[1L]])
	expect_s3_class(content, "null")
})
test_that("patterns with an absurdly dense grid draw nothing instead of exhausting memory (issue #119)", {
	expect_silent(check_grid_density(list(x = seq_len(3000), y = seq_len(3000))))
	expect_error(
		check_grid_density(list(x = seq_len(4000), y = seq_len(4000))),
		class = "gridpattern_grid_too_dense"
	)

	local_temp_dev() # a 7in by 7in `pdf(NULL)` device
	# ("pch" and "polygon_tiling" wrap the null grobs of their "regular_polygon" patterns in a `gTree()`)
	patterns <- c("circle", "pch", "polygon_tiling", "regular_polygon", "rose", "text", "weave")
	for (pattern in patterns) {
		# 20000 by 20000 grid points
		expect_true(draws_nothing(pattern_content_grob(pattern, spacing = 1e-4)))
	}
	expect_true(draws_nothing(pattern_content_grob("hatch", type = "cendree", spacing = 1e-4)))
	# but a merely dense grid (200 by 200 points) is drawn
	expect_false(draws_nothing(pattern_content_grob("circle", spacing = 0.01)))
})
test_that("every lobe of a self-intersecting boundary is filled", {
	# the edges of this "bow tie" cross at (0.5, 0.5)
	x <- c(0, 1, 0, 1)
	y <- c(0, 1, 1, 0)
	bowtie_sf <- convert_polygon_df_to_polygon_sf(create_polygon_df(x, y))
	expect_true(sf::st_is_valid(bowtie_sf))
	expect_equal(sf::st_area(bowtie_sf), 0.5) # (previously `0.25`: one lobe)
	# (a boundary with a degenerate i.e. zero-area polygon still buffers like a line)
	collinear_sf <- convert_polygon_df_to_polygon_sf(
		create_polygon_df(c(0, 1, 2), c(0, 0, 0)),
		buffer_dist = 0.1
	)
	expect_equal(sf::st_area(collinear_sf), 0.1 * (2 * 2 + pi * 0.1), tolerance = 0.01)

	vdiffr::expect_doppelganger("bowtie_stripe", function() {
		grid.pattern_stripe(x, y, fill = "blue", density = 0.4)
	})
	vdiffr::expect_doppelganger("bowtie_crosshatch", function() {
		grid.pattern_crosshatch(x, y, fill = "blue", fill2 = "red", density = 0.4)
	})
	vdiffr::expect_doppelganger("bowtie_circle", function() {
		grid.pattern_circle(x, y, fill = "blue", density = 0.6, spacing = 0.1)
	})
})

test_that("a `pattern` of `NA` draws nothing (like \"none\")", {
	expect_identical(patternGrob(NA)$entry, patternGrob("none")$entry)
})
