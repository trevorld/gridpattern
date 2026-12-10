test_raster <- function(ref_png, fn, update = FALSE) {
	f <- file.path("../figs/array", ref_png)
	if (update) {
		my_png(f, fn)
	}
	ref <- magick::image_read(f)

	tmpfile <- tempfile(fileext = ".png")
	my_png(tmpfile, fn)
	image <- magick::image_read(tmpfile)
	unlink(tmpfile)

	diff <- magick::image_compare(image, ref, "AE")
	bool <- attr(diff, "distortion") < 0.01
	if (!bool) {
		grDevices::dev.new()
		grid::grid.text(ref_png, y = 0.95)
		grid::pushViewport(grid::viewport(x = 0.25, width = 0.5))
		grid::grid.text("ref", y = 0.9)
		grid::grid.raster(ref)
		grid::popViewport()
		grid::pushViewport(grid::viewport(x = 0.75, width = 0.5))
		grid::grid.text("new", y = 0.9)
		grid::grid.raster(image)
		grid::popViewport()
	}
	expect_true(bool)
}

my_png <- function(f, fn) {
	with_temp_dev(function() grDevices::png(f, type = "cairo", width = 240, height = 240), fn())
}

test_that("array patterns works as expected", {
	withr::local_preserve_seed() # loading {magick} and random patterns use the RNG
	skip_on_ci()
	skip_on_cran()
	skip_if_not(capabilities("cairo"))
	skip_if_not_installed("magick", "2.7.4")
	skip_if_not_installed("ragg")

	x <- 0.5 + 0.5 * cos(seq(2 * pi / 4, by = 2 * pi / 6, length.out = 6))
	y <- 0.5 + 0.5 * sin(seq(2 * pi / 4, by = 2 * pi / 6, length.out = 6))
	test_raster("gradient.png", function() {
		grid.pattern_gradient(
			x,
			y,
			fill = "blue",
			fill2 = "green",
			orientation = "radial",
			use_R4.1_gradients = FALSE
		)
	})
	test_raster("gradient_horizontal.png", function() {
		grid.pattern_gradient(
			x,
			y,
			fill = "blue",
			fill2 = "green",
			orientation = "horizontal",
			use_R4.1_gradients = FALSE
		)
	})
	logo_filename <- system.file("img", "Rlogo.png", package = "png")
	test_raster("image.png", function() {
		grid.pattern_image(x, y, filename = logo_filename, type = "fit")
	})
	test_raster("image_expand.png", function() {
		grid.pattern_image(x, y, filename = logo_filename, type = "expand")
	})
	test_raster("image_tile.png", function() {
		grid.pattern_image(x, y, filename = logo_filename, type = "tile", scale = -2)
	})
	test_raster("image_none.png", function() {
		grid.pattern_image(x, y, filename = logo_filename, type = "none", scale = -1)
	})
	test_raster("image_squish.png", function() {
		grid.pattern_image(x, y, filename = logo_filename, type = "squish")
	})
	test_raster("hatch_azure.png", function() {
		grid.pattern_hatch(x, y, type = "azure", colour = "black", spacing = 0.1)
	})
	test_raster("hatch_gules.png", function() {
		grid.pattern_hatch(x, y, type = "gules", colour = "black", spacing = 0.1)
	})
	test_raster("hatch_sable.png", function() {
		grid.pattern_hatch(x, y, type = "sable", colour = "black", spacing = 0.1)
	})
	test_raster("hatch_sanguine.png", function() {
		grid.pattern_hatch(x, y, type = "sanguine", colour = "black", spacing = 0.1)
	})
	test_raster("hatch_or.png", function() {
		grid.pattern_hatch(x, y, type = "or", colour = "black", spacing = 0.1)
	})
	test_raster("hatch_cendree.png", function() {
		grid.pattern_hatch(x, y, type = "cendree", colour = "black", spacing = 0.1)
	})
	test_raster("hatch_olive.png", function() {
		grid.pattern_hatch(x, y, type = "olive", colour = "black", spacing = 0.1)
	})
	test_raster("hatch_proper.png", function() {
		grid.pattern_hatch(
			x,
			y,
			type = "proper",
			subtype = "fox-davies",
			colour = "black",
			spacing = 0.1
		)
	})
	test_raster("hatch_steel.png", function() {
		grid.pattern_hatch(
			x,
			y,
			type = "steel",
			subtype = "goodman",
			colour = "black",
			spacing = 0.1
		)
	})
	test_raster("hatch_copper.png", function() {
		grid.pattern_hatch(
			x,
			y,
			type = "copper",
			subtype = "goodman",
			colour = "black",
			spacing = 0.1
		)
	})
	test_raster("hatch_unicode_orange.png", function() {
		grid.pattern_hatch(
			x,
			y,
			type = "orange",
			subtype = "unicode",
			colour = "black",
			spacing = 0.1
		)
	})
	test_raster("hatch_unicode_grey.png", function() {
		grid.pattern_hatch(
			x,
			y,
			type = "grey",
			subtype = "unicode",
			colour = "black",
			spacing = 0.1
		)
	})
	test_raster("line.png", function() {
		grid.pattern_line(x, y, colour = "black", angle = 0, spacing = 0.1)
	})
	test_raster("line_stagger.png", function() {
		grid.pattern_line(
			x,
			y,
			colour = "black",
			angle = 0,
			spacing = 0.1,
			linetype = "dashed",
			stagger = TRUE
		)
	})
	test_raster("magick.png", function() {
		grid.pattern_magick(x, y, type = "octagons", fill = "blue", scale = 2)
	})
	test_raster("placeholder.png", function() grid.pattern_placeholder(x, y, type = "bear"))

	test_raster("plasma_zero.png", function() {
		grid.pattern_plasma(x = c(0.5, 0.5, 0.5, 0.5), y = c(0, 1, 1, 0), fill = "green")
	})

	test_raster("plasma.png", function() {
		magick::magick_set_seed(42) # introduced in v2.7.4
		grid.pattern_plasma(x, y, fill = "green")
	})

	playing_card_symbols <- c("\u2660", "\u2665", "\u2666", "\u2663")
	test_raster("text.png", function() {
		grid.pattern_text(
			x,
			y,
			shape = playing_card_symbols,
			colour = c("black", "red", "red", "black"),
			use_R4.1_masks = TRUE,
			size = 18,
			spacing = 0.1,
			angle = 0
		)
	})

	gp <- gpar(fill = c("blue", "red", "yellow", "green"), col = "black")
	test_raster("rose.png", function() {
		grid.pattern_rose(
			x,
			y,
			spacing = 0.15,
			density = 0.5,
			angle = 0,
			use_R4.1_masks = NULL,
			frequency = 1:4,
			gp = gp
		)
	})

	create_pattern_simple <- function(width, height, params, legend) {
		choice <- params$pattern_type
		if (is.null(choice) || is.na(choice) || !is.character(choice)) {
			choice <- 'a'
		}
		values <- switch(
			choice,
			a = rep(c(0, 1, 0, 1, 1, 0, 0, 1, 1, 1), each = 3),
			b = rep(c(1, 0, 0, 1, 0.5, 0.5, 1, 1, 0, 0, 0, 0, 0, 0.5), each = 7),
			c = rep(seq(0, 1, 0.05), each = 7),
			rep(c(0, 1, 0, 1, 1, 0, 0, 1, 1, 1), each = 3)
		)
		simple_array <- array(values, dim = c(height, width, 4))

		simple_array
	}
	withr::local_options(ggpattern_array_funcs = list(simple = create_pattern_simple))
	test_raster("simple.png", function() grid.pattern("simple", x, y, type = "b"))

	# clippingPathGrob()
	clippee <- patternGrob(
		"circle",
		gp = gpar(col = "black", fill = "yellow"),
		spacing = 0.1,
		density = 0.5
	)
	angle <- seq(2 * pi / 4, by = 2 * pi / 6, length.out = 7)
	x_hex_outer <- 0.5 + 0.5 * cos(angle)
	y_hex_outer <- 0.5 + 0.5 * sin(angle)
	x_hex_inner <- 0.5 + 0.25 * cos(rev(angle))
	y_hex_inner <- 0.5 + 0.25 * sin(rev(angle))
	clipper <- grid::pathGrob(
		x = c(x_hex_outer, x_hex_inner),
		y = c(y_hex_outer, y_hex_inner),
		id = rep(1:2, each = 7),
		rule = "evenodd"
	)

	clipped <- clippingPathGrob(
		clippee,
		clipper,
		use_R4.1_clipping = FALSE,
		png_device = png_cairo
	)
	test_raster("clipGrob_cairo.png", function() grid.draw(clipped))

	clipped <- clippingPathGrob(clippee, clipper, use_R4.1_clipping = NULL)
	test_raster("clipGrob_feature.png", function() grid.draw(clipped))

	png_device <- ragg::agg_png # the device of the reference image
	test_raster("clipGrob_manual.png", function() {
		clipped <- gridpattern_mask_raster_manual(clippee, clipper_masker(clipper), 72, png_device)
		grid.draw(clipped)
	})

	clipped <- clippingPathGrob(clippee, clipper, use_R4.1_clipping = FALSE)
	test_raster("clipGrob_ragg.png", function() grid.draw(clipped))

	# alphaMaskGrob()
	clippee2 <- rectGrob(gp = gpar(fill = "blue", col = NA))
	clipper2 <- editGrob(clipper, gp = gpar(col = NA, fill = "black"))
	clipper3 <- editGrob(clipper2, gp = gpar(col = "black", lwd = 20, fill = rgb(0, 0, 0, 0.5)))

	masked <- alphaMaskGrob(clippee2, clipper3, use_R4.1_masks = FALSE, png_device = png_cairo)
	test_raster("alphaMaskGrob_cairo.png", function() {
		grid.draw(masked)
	})

	masked <- alphaMaskGrob(clippee2, clipper3, use_R4.1_masks = NULL)
	test_raster("alphaMaskGrob_feature.png", function() grid.draw(masked))

	test_raster("alphaMaskGrob_manual.png", function() {
		masked <- gridpattern_mask_raster_manual(clippee2, clipper3, 72, png_device)
		grid.draw(masked)
	})

	masked <- alphaMaskGrob(clippee, clipper2, use_R4.1_masks = FALSE)
	test_raster("alphaMaskGrob_ragg.png", function() grid.draw(masked))

	# ambient
	skip_if_not_installed("ambient")
	test_raster("ambient.png", function() {
		set.seed(42)
		grid.pattern_ambient(x, y, fill = "green", fill2 = "blue")
	})
	test_raster("ambient_worley.png", function() {
		set.seed(42)
		grid.pattern_ambient(x, y, type = "worley", fill = "green", fill2 = "blue")
	})
})

test_that("`grobCoords()` of a pattern is its boundary", {
	local_temp_dev(function() grDevices::pdf(NULL, width = 2, height = 2))
	x <- c(0, 1, 1, 0, 0.2, 0.5, 0.8)
	y <- c(0, 0, 1, 1, 0.2, 0.8, 0.2)
	id <- c(1, 1, 1, 1, 2, 2, 2)
	vp <- viewport(width = 0.5, height = 0.5)
	boundary <- polygonGrob(x, y, id = id, vp = vp, name = "boundary")
	for (pattern in c("stripe", "rose", "text", "plasma", "none")) {
		g <- patternGrob(pattern, x, y, id = id, vp = vp, name = "boundary")
		expect_equal(grobCoords(g, closed = TRUE), grobCoords(boundary, closed = TRUE))
		expect_equal(grobCoords(g, closed = FALSE), grobCoords(boundary, closed = FALSE))
	}
	# a scalar `id`, a numeric legend key, and nested in a `gTree()`
	triangle <- polygonGrob(x[5:7], y[5:7], name = "triangle")
	expect_equal(
		grobCoords(patternGrob("stripe", x[5:7], y[5:7], legend = 2, name = "triangle"), TRUE),
		grobCoords(triangle, TRUE)
	)
	expect_equal(
		grobCoords(
			grobTree(patternGrob("rose", x[5:7], y[5:7], name = "triangle"), name = "t"),
			TRUE
		),
		grobCoords(grobTree(triangle, name = "t"), TRUE)
	)
})

test_that("the raster fallbacks of masks and clipping paths check their `res`", {
	local_temp_dev()
	box <- rectGrob()
	expect_res_error <- function(res, regexp) {
		masked <- alphaMaskGrob(box, box, use_R4.1_masks = FALSE, res = res)
		expect_error(makeContent(masked), regexp)
		clipped <- clippingPathGrob(box, box, use_R4.1_clipping = FALSE, res = res)
		expect_error(makeContent(clipped), regexp)
	}
	for (res in list(0, -72, Inf, c(72, 96), "72")) {
		expect_res_error(res, "`res` must be a single positive number")
	}
	# an unset `res` is the `ggpattern_res` option
	withr::local_options(ggpattern_res = 0)
	for (res in list(NULL, NA)) {
		expect_res_error(res, "ggpattern_res.*must be a single positive number")
	}
	# native masks and clipping paths don't use a resolution
	expect_no_error(makeContent(alphaMaskGrob(box, box, use_R4.1_masks = TRUE)))
	expect_no_error(makeContent(clippingPathGrob(box, box, use_R4.1_clipping = TRUE, res = 0)))
})

test_that("raster fallbacks draw nothing instead of erroring if their raster would be empty (issue #147)", {
	local_temp_dev() # `pdf(NULL)`
	box <- rectGrob(width = unit(2, "cm"), height = unit(1, "cm"), gp = gpar(fill = "blue"))
	points <- pointsGrob(0.5, 0.5) # (the whole viewport is rasterised)
	png_devices <- list(NULL)
	if (all(capabilities(c("cairo", "png")))) {
		png_devices <- c(png_devices, list(grDevices::png, png_cairo))
	}
	draws_raster <- function(grob) {
		expect_no_error(grid.draw(grob))
		inherits(grid.force(grob)$children[[1L]], "rastergrob")
	}
	sizes <- list(unit(0, "cm"), unit(-0.5, "bigpts"), unit(0.25, "bigpts"), unit(2, "in"))
	for (width in sizes) {
		for (height in sizes) {
			# (thinner than half a pixel at the default resolution)
			empty <- min(convertUnit(unit.c(width, height), "bigpts", valueOnly = TRUE)) < 0.4
			pushViewport(viewport(width = width, height = height))
			for (png_device in png_devices) {
				for (grob in list(box, points)) {
					masked <- alphaMaskGrob(
						box,
						grob,
						use_R4.1_masks = FALSE,
						png_device = png_device
					)
					expect_equal(draws_raster(masked), !empty)
					clipped <- clippingPathGrob(
						box,
						grob,
						use_R4.1_clipping = FALSE,
						png_device = png_device
					)
					expect_equal(draws_raster(clipped), !empty)
				}
			}
			popViewport()
		}
	}
	skip_if(getRversion() < "4.2.0") # the bounding box of the masker / clipper and filling "text" grobs
	# the (padded) masker only overlaps the sliver of a pixel left over
	# by a viewport whose width isn't a whole number of pixels
	pushViewport(viewport(width = unit(100.3, "bigpts"), height = unit(1, "in")))
	sliver <- rectGrob(
		x = unit(1, "npc") + unit(1.8, "bigpts"),
		width = unit(1, "bigpts"),
		just = "left"
	)
	expect_null(raster_region(sliver, 72))
	expect_false(draws_raster(clippingPathGrob(box, sliver, use_R4.1_clipping = FALSE, res = 72)))
	popViewport()
	# the mask of a numeric legend key is drawn in the key's viewport (not the zoomed one)
	pushViewport(viewport(width = unit(0.3, "bigpts"), height = unit(2, "in")))
	key <- as.patternGrob(textGrob("hello"), "stripe", use_R4.1_masks = FALSE, legend = 6)
	expect_no_error(grid.draw(key))
	popViewport()
})

test_that("raster fallbacks only rasterise the bounding box of the masker / clipper", {
	withr::local_preserve_seed() # building the "plasma" pattern uses the RNG
	skip_if_not_installed("ragg")
	local_temp_dev(function() grDevices::pdf(NULL, width = 2, height = 2)) # 200 x 200 pixels at `res = 100`
	# the left of the bounding box isn't where a ray west from its centre meets the triangle
	triangle <- polygonGrob(c(0.25, 0.75, 0.4), c(0.25, 0.35, 0.75), gp = gpar(col = NA))
	# padded by a couple pixels and snapped to whole pixels
	expect_equal(
		unlist(raster_region(triangle, 100)),
		c(x = 48, y = 48, width = 104, height = 104) / 200
	)
	# a masker's strokes count too (but not if it has no colour)
	expect_equal(
		unlist(raster_region(triangle, 100, stroke = TRUE)),
		unlist(raster_region(triangle, 100))
	)
	stroked <- editGrob(triangle, gp = gpar(col = "black", lwd = 96 / 100))
	expect_equal(
		unlist(raster_region(stroked, 100, stroke = TRUE)),
		c(x = 47, y = 47, width = 106, height = 106) / 200
	)
	# clamped to the viewport
	expect_equal(
		unlist(raster_region(polygonGrob(c(-1, 0.5, 0.5), c(0.5, 0.5, 2)), 100)),
		c(x = 0, y = 98, width = 102, height = 102) / 200
	)
	expect_null(raster_region(polygonGrob(c(2, 3, 3), c(2, 2, 3)), 100))
	# `gTree()` maskers (whose `grobWidth()` is zero) incl. children from `makeContent()`
	skip_if_not(getRversion() >= "4.2.0")
	expect_equal(raster_region(grobTree(triangle), 100), raster_region(triangle, 100))
	expect_equal(
		raster_region(grobTree(triangle, vp = viewport(width = 0.5, height = 0.5)), 100),
		lapply(list(x = 73, y = 73, width = 54, height = 54), function(v) v / 200)
	)
	# a pattern's outline is its boundary (even if its children are masked or rasterised)
	for (pattern in c("stripe", "rose", "plasma")) {
		g <- patternGrob(pattern, c(0.25, 0.75, 0.4), c(0.25, 0.35, 0.75))
		expect_equal(raster_region(g, 100), raster_region(triangle, 100))
	}
	# open shapes
	expect_equal(
		unlist(raster_region(segmentsGrob(0.25, 0.25, 0.75, 0.75), 100)),
		c(x = 48, y = 48, width = 104, height = 104) / 200
	)
	# grobs whose coordinates we don't know rasterise the whole viewport
	expect_equal(raster_region(grobTree(triangle, rasterGrob(matrix(1))), 100), full_region())
	expect_equal(raster_region(pointsGrob(0.5, 0.5), 100), full_region())

	masked <- grid.force(alphaMaskGrob(rectGrob(), triangle, use_R4.1_masks = FALSE, res = 100))
	expect_equal(dim(masked$children[[1]]$raster)[1:2], c(104, 104))
	clipped <- grid.force(clippingPathGrob(
		rectGrob(),
		triangle,
		use_R4.1_clipping = FALSE,
		res = 100
	))
	expect_equal(dim(clipped$children[[1]]$raster)[1:2], c(104, 104))
	outside <- polygonGrob(c(2, 3, 3), c(2, 2, 3))
	masked <- grid.force(alphaMaskGrob(rectGrob(), outside, use_R4.1_masks = FALSE))
	expect_s3_class(masked$children[[1]], "null")
})

test_that("the manual raster fallback of `clippingPathGrob()` matches native clipping paths", {
	skip_if_not_installed("ragg", "1.2.0")
	skip_if_not(getRversion() >= "4.1.0") # native clipping paths
	alpha <- function(grob) {
		draw_png_array(ragg::agg_png, list(width = 100, height = 100), 72, grid.draw(grob))[,, 4L]
	}
	clippee <- rectGrob(gp = gpar(fill = "blue", col = NA))
	native <- function(clipper) {
		alpha(clippingPathGrob(clippee, clipper, use_R4.1_clipping = TRUE))
	}
	local_mocked_bindings(device_supports_clipping = function(png_device) FALSE)
	manual <- function(clipper) {
		alpha(clippingPathGrob(
			clippee,
			clipper,
			use_R4.1_clipping = FALSE,
			png_device = ragg::agg_png,
			res = 72 # the resolution of `alpha()`
		))
	}

	# anti-aliased edges (#117)
	circle <- circleGrob(r = 0.4)
	expect_true(any(native(circle) > 0 & native(circle) < 1))
	expect_equal(manual(circle), native(circle), tolerance = 0.01)

	# ignores the graphical parameters of the clipper and its children (#117)
	stroked <- rectGrob(width = 0.5, height = 0.5, gp = gpar(fill = NA, col = "black", lwd = 40))
	semi <- editGrob(circle, gp = gpar(fill = grDevices::rgb(0, 0, 0, 0.5)))
	nested <- grobTree(
		circleGrob(r = 0.3, gp = gpar(fill = NA, col = "red", lwd = 20)),
		rectGrob(x = 0.8, width = 0.2, gp = gpar(fill = "white")),
		gp = gpar(alpha = 0.3)
	)
	for (clipper in list(stroked, semi, nested)) {
		expect_equal(manual(clipper), native(clipper), tolerance = 0.01)
	}
})

test_that("`as_rgba()` works as expected", {
	grey <- matrix(c(0, 0.5, 1, 0.25), 2L)
	expect_equal(as_rgba(grey)[,, 1L], grey)
	expect_equal(as_rgba(grey)[,, 3L], grey)
	expect_equal(as_rgba(grey)[,, 4L], matrix(1, 2L, 2L))
	grey_alpha <- array(c(grey, 1 - grey), c(2L, 2L, 2L))
	expect_equal(as_rgba(grey_alpha)[,, 2L], grey)
	expect_equal(as_rgba(grey_alpha)[,, 4L], 1 - grey)
	rgb <- array(runif(12), c(2L, 2L, 3L))
	expect_equal(as_rgba(rgb)[,, 1:3], rgb)
	expect_equal(as_rgba(rgb)[,, 4L], matrix(1, 2L, 2L))
	rgba <- array(runif(16), c(2L, 2L, 4L))
	expect_equal(as_rgba(rgba), rgba)
})

test_that("the child of `clippingPathGrob()` is always named \"clip\"", {
	skip_if_not_installed("ragg", "1.2.0")
	skip_if_not(getRversion() >= "4.1.0") # native clipping paths
	local_temp_dev(function() grDevices::pdf(NULL, width = 2, height = 2))
	child_name <- function(clipper = circleGrob(), ...) {
		names(grid.force(clippingPathGrob(rectGrob(), clipper, ...))$children)
	}
	expect_equal(child_name(use_R4.1_clipping = TRUE), "clip") # native
	outside <- rectGrob(x = 2, width = 0.5)
	expect_equal(child_name(outside, use_R4.1_clipping = FALSE), "clip") # no overlap
	expect_equal(child_name(use_R4.1_clipping = FALSE), "clip") # `ragg::agg_capture()`
	expect_equal(child_name(use_R4.1_clipping = FALSE, png_device = ragg::agg_png), "clip") # straight
	local_mocked_bindings(device_supports_clipping = function(png_device) FALSE)
	expect_equal(child_name(use_R4.1_clipping = FALSE, png_device = ragg::agg_png), "clip") # manual
})

test_that("the child of `alphaMaskGrob()` is always named \"alpha_mask\"", {
	skip_if_not_installed("ragg", "1.2.0")
	skip_if_not(getRversion() >= "4.1.0") # native masks
	local_temp_dev(function() grDevices::pdf(NULL, width = 2, height = 2))
	child_name <- function(masker = circleGrob(), ...) {
		names(grid.force(alphaMaskGrob(rectGrob(), masker, ...))$children)
	}
	expect_equal(child_name(use_R4.1_masks = TRUE), "alpha_mask") # native
	outside <- rectGrob(x = 2, width = 0.5)
	expect_equal(child_name(outside, use_R4.1_masks = FALSE), "alpha_mask") # no overlap
	expect_equal(child_name(use_R4.1_masks = FALSE), "alpha_mask") # `ragg::agg_capture()`
	expect_equal(child_name(use_R4.1_masks = FALSE, png_device = ragg::agg_png), "alpha_mask") # straight
	local_mocked_bindings(device_supports_masks = function(png_device) FALSE)
	expect_equal(child_name(use_R4.1_masks = FALSE, png_device = ragg::agg_png), "alpha_mask") # manual
})

test_that("`png(type = \"cairo\")` supports the raster fallbacks' native features", {
	skip_if_not(all(capabilities(c("cairo", "png"))))
	# before R 4.2 we can't tell Windows' Cairo `png()` from its GDI `png()`
	skip_if(.Platform$OS.type == "windows" && getRversion() < "4.2.0")
	expect_true(device_supports_clipping(png_cairo))
	expect_true(device_supports_masks(png_cairo))
	# with a transparent background
	circle <- circleGrob(r = 0.3, gp = gpar(fill = "black", col = NA))
	alpha <- draw_png_array(png_cairo, list(width = 20, height = 20), 72, grid.draw(circle))[,, 4L]
	expect_equal(alpha[c(1L, 10L), c(1L, 10L)], matrix(c(0, 0, 0, 1), 2L))
})

test_that("an unset `res` of the raster fallbacks uses the device resolution", {
	skip_if_not_installed("ragg")
	local_temp_dev(function() grDevices::pdf(NULL, width = 2, height = 2))
	for (res in list(NULL, NA, NaN)) {
		masked <- grid.force(alphaMaskGrob(
			rectGrob(),
			rectGrob(),
			use_R4.1_masks = FALSE,
			res = res
		))
		expect_equal(dim(masked$children[[1]]$raster)[1:2], rep(round(2 * 1.14 * 72), 2))
		clipped <- grid.force(clippingPathGrob(
			rectGrob(),
			rectGrob(),
			use_R4.1_clipping = FALSE,
			res = res
		))
		expect_equal(dim(clipped$children[[1]]$raster)[1:2], rep(round(2 * 1.14 * 72), 2))
	}
})

test_that("unknown and removed placeholder types are classed errors", {
	expect_error(
		fetch_placeholder_img(type = "boar"),
		'Unknown placeholder type "boar"',
		class = "gridpattern_unknown_placeholder"
	)
	removed <- c("beard", "flickr", "lorempixel", "placeimg")
	removed <- c(removed, paste0(removed, "bw"))
	expect_false(any(removed %in% names_placeholder))
	expect_setequal(names(removed_placeholder_urls), removed)
	for (type in removed) {
		err <- expect_error(
			fetch_placeholder_img(type = type),
			"no longer supported",
			class = "gridpattern_removed_placeholder"
		)
		expect_s3_class(err, "gridpattern_unknown_placeholder")
		expect_equal(err$type, type)
		expect_match(conditionMessage(err), removed_placeholder_urls[[type]], fixed = TRUE)
	}
	for (type in list(c("boar", "pig"), character(0), 1, NA_character_)) {
		expect_error(
			fetch_placeholder_img(type = type),
			"single string",
			class = "gridpattern_unknown_placeholder"
		)
	}
	skip_if_not_installed("magick")
	png_file <- tempfile(fileext = ".png")
	on.exit(unlink(png_file))
	png(png_file)
	# an error while drawing leaves the device locked so `dev.off()` warns
	on.exit(suppressWarnings(dev.off()), add = TRUE, after = FALSE)
	expect_error(
		grid.pattern_placeholder(type = "placeimg"),
		class = "gridpattern_removed_placeholder"
	)
})

test_that("custom placeholder service URL templates", {
	expect_true(is_placeholder_template("https://example.com/{width}/{height}"))
	expect_true(is_placeholder_template("https://example.com/{width}"))
	expect_false(is_placeholder_template("https://example.com/400/300"))
	expect_false(is_placeholder_template("bear"))
	expect_error(
		fetch_placeholder_img(type = "https://example.com/400/300"),
		"URL template",
		class = "gridpattern_unknown_placeholder"
	)

	skip_if_not_installed("magick")
	# a local file template so we needn't access the internet
	dir <- tempfile()
	dir.create(dir)
	on.exit(unlink(dir, recursive = TRUE))
	magick::image_write(magick::image_blank(20, 10, "red"), file.path(dir, "p_20_10.png"))
	magick::image_write(magick::image_blank(8, 8, "blue"), file.path(dir, "p_30.png"))

	img <- fetch_placeholder_img(20, 10, type = file.path(dir, "p_{width}_{height}.png"))
	expect_equal(dim(convert_img_to_array(img)), c(10L, 20L, 4L))
	# an image of the wrong size is scaled to cover the area and cropped
	img <- fetch_placeholder_img(30, 12, type = file.path(dir, "p_{width}.png"))
	expect_equal(dim(convert_img_to_array(img)), c(12L, 30L, 4L))
	# nothing but `{width}` and `{height}` is interpolated
	expect_error(
		fetch_placeholder_img(30, 12, type = file.path(dir, "p_{width}_{stop('boo')}.png")),
		"couldn't read"
	)
})
