#' Placeholder image patterned grobs
#'
#' `grid.pattern_placeholder()` draws a placeholder image pattern onto the graphic device.
#' `names_placeholder` are character vectors of supported placeholder types.
#'
#' @inheritParams grid.pattern_plasma
#' @param type Image source.  `names_placeholder` is a vector of supported values.
#'             If you would like only greyscale images append `bw` to the name.
#'             To use another placeholder image service instead give its URL template i.e.
#'             a string containing `{width}` and/or `{height}`
#'             such as `"https://placebear.com/{width}/{height}"`.
#'             These are replaced by the requested image width and height in pixels
#'             (nothing else in the template is interpolated)
#'             and if the image fetched doesn't have those dimensions
#'             it is scaled (keeping its aspect ratio) to cover them and then cropped.
#'             Any other value is an error of class `"gridpattern_unknown_placeholder"` when drawn;
#'             if it is a type that was removed because its web service is no longer available
#'             the error also has class `"gridpattern_removed_placeholder"`.
#' @return A grid grob object invisibly.  If `draw` is `TRUE` then also draws to the graphic device as a side effect.
#' @examples
#'   if (requireNamespace("magick")) {
#'     x_hex <- 0.5 + 0.5 * cos(seq(2 * pi / 4, by = 2 * pi / 6, length.out = 6))
#'     y_hex <- 0.5 + 0.5 * sin(seq(2 * pi / 4, by = 2 * pi / 6, length.out = 6))
#'     # requires internet connection to download from placeholder image websites
#'     try(grid.pattern_placeholder(x_hex, y_hex, type="bear"))
#'
#'     # a custom placeholder image service
#'     grid::grid.newpage()
#'     url <- "https://picsum.photos/{width}/{height}?blur"
#'     try(grid.pattern_placeholder(x_hex, y_hex, type = url))
#'   }
#'
#'   print(names_placeholder)
#' @seealso [reset_image_cache()] resets the image cache used by [grid.pattern_image()] and `grid.pattern_placeholder()`.
#' @export
grid.pattern_placeholder <- function(
	x = c(0, 0, 1, 1),
	y = c(1, 0, 0, 1),
	id = 1L,
	...,
	type = "bear",
	alpha = gp$alpha %||% NA_real_,
	aspect_ratio = NA,
	key_scale_factor = 1,
	res = NULL,
	default.units = "npc",
	name = NULL,
	gp = gpar(),
	draw = TRUE,
	vp = NULL
) {
	grid.pattern(
		"gridpattern::placeholder",
		x,
		y,
		id,
		type = type,
		alpha = alpha,
		aspect_ratio = aspect_ratio,
		key_scale_factor = key_scale_factor,
		res = res,
		default.units = default.units,
		name = name,
		gp = gp,
		draw = draw,
		vp = vp
	)
}

## URL templates of all placeholder types
placeholder_urls <- c(
	bear = "https://placebear.com/{width}/{height}",
	bearbw = "https://placebear.com/g/{width}/{height}",
	cage = "https://placecage.lucidinternets.com/{width}/{height}",
	cagebw = "https://placecage.lucidinternets.com/g/{width}/{height}",
	dummy = "https://dummyimage.com/{width}x{height}",
	dummybw = "https://dummyimage.com/{width}x{height}/fff/000",
	keanu = "https://placekeanu.com/{width}/{height}",
	keanubw = "https://placekeanu.com/{width}/{height}/g",
	kitten = "https://placecats.com/{width}/{height}",
	kittenbw = "https://placecats.com/g/{width}/{height}",
	murray = "https://fillmurray.lucidinternets.com/{width}/{height}",
	murraybw = "https://fillmurray.lucidinternets.com/g/{width}/{height}",
	picsum = "https://picsum.photos/{width}/{height}",
	picsumbw = "https://picsum.photos/{width}/{height}?grayscale",
	placeholder = "https://placehold.co/{width}x{height}/png",
	placeholderbw = "https://placehold.co/{width}x{height}/000000/FFFFFF/png",
	seagal = "https://stevensegallery.lucidinternets.com/{width}/{height}",
	seagalbw = "https://stevensegallery.lucidinternets.com/g/{width}/{height}"
)

## All placeholder names

#' @rdname grid.pattern_placeholder
#' @export
names_placeholder <- names(placeholder_urls)

#' Fetch a placeholder image of the correct dimensions
#'
#' Fetch a placeholder image from one of the sites used by web designers.  Append
#' 'bw' to the name to fetch greyscale images instead of colour.
#'
#' \describe{
#'   \item{`bear`}{ - Bears from \url{https://placebear.com/}}
#'   \item{`cage`}{ - Nicholas Cage images from \url{https://placecage.lucidinternets.com}}
#'   \item{`dummy`}{ - Numeric placeholder images from \url{https://dummyimage.com}}
#'   \item{`keanu`}{ - Keanu Reeves images from \url{https://placekeanu.com}}
#'   \item{`kitten`}{ - Kittens from \url{https://placecats.com/}}
#'   \item{`murray`}{ - Bill Murrary images from \url{https://fillmurray.lucidinternets.com}}
#'   \item{`picsum`}{ - Images from \url{https://picsum.photos/}}
#'   \item{`placeholder`}{ - Numeric placeholder images from \url{placehold.co}}
#'   \item{`seagal`}{ - Steven Seagal images from \url{https://stevensegallery.lucidinternets.com/}}
#' }
#'
#' @param width,height image dimensions
#' @param type specify the server from which to fetch images. default: 'kitten'
#'
#' @noRd
fetch_placeholder_img <- function(width = 100, height = 100, type = 'dummy') {
	width <- as.integer(width)
	height <- as.integer(height)

	if (!rlang::is_string(type)) {
		abort_unknown_placeholder(type)
	}
	template <- if (is_placeholder_template(type)) type else unname(placeholder_urls[type])
	if (is.na(template)) {
		abort_unknown_placeholder(type)
	}
	img_url <- gsub("{width}", width, template, fixed = TRUE)
	img_url <- gsub("{height}", height, img_url, fixed = TRUE)
	img <- img_read_memoised(filename = img_url)

	# a service needn't return an image of exactly the requested size
	info <- magick::image_info(img)
	if (info$width[1L] != width || info$height[1L] != height) {
		img <- fill_area_with_img(img[1L], width, height, type = "expand")
	}
	img
}

# A custom placeholder service is a URL template with `{width}` and/or `{height}`
is_placeholder_template <- function(type) {
	grepl("{width}", type, fixed = TRUE) || grepl("{height}", type, fixed = TRUE)
}

# Previously supported placeholder types (sans any "bw" suffix) and why they no longer work
removed_placeholders <- c(
	beard = "its web service <https://placebeard.it> has been suspended",
	flickr = "its web service <https://loremflickr.com> is no longer available",
	lorempixel = "its web service <https://lorempixel.com> has been unavailable since 2022",
	placeimg = "its web service <https://placeimg.com> was shut down in July 2023"
)

# Their old URL templates (in case a service is ever restored)
removed_placeholder_urls <- c(
	beard = "https://placebeard.it/{width}/{height}",
	beardbw = "https://placebeard.it/g/{width}/{height}",
	flickr = "https://loremflickr.com/{width}/{height}",
	flickrbw = "https://loremflickr.com/g/{width}/{height}/all",
	lorempixel = "http://lorempixel.com/{width}/{height}",
	lorempixelbw = "http://lorempixel.com/g/{width}/{height}",
	placeimg = "http://placeimg.com/{width}/{height}/any",
	placeimgbw = "http://placeimg.com/{width}/{height}/any/grayscale"
)

abort_unknown_placeholder <- function(type) {
	removed_class <- NULL
	template_hint <- paste(
		"A URL template such as \"https://placebear.com/{width}/{height}\"",
		"uses a custom placeholder service."
	)
	if (!rlang::is_string(type)) {
		msg <- "The placeholder `type` must be a single string."
	} else if (is.na(reason <- removed_placeholders[sub("bw$", "", type)])) {
		msg <- glue('Unknown placeholder type "{type}".')
	} else {
		msg <- c(
			glue('The placeholder type "{type}" is no longer supported.'),
			x = glue('It was removed since {reason}.')
		)
		removed_class <- "gridpattern_removed_placeholder"
		# `paste0()` not `glue()` since the template contains braces
		template_hint <- paste0(
			"If its web service is ever restored its old URL template ",
			"`type = \"",
			removed_placeholder_urls[[type]],
			"\"` may be used."
		)
	}
	abort(
		c(
			msg,
			i = "See `names_placeholder` for supported placeholder types.",
			i = template_hint
		),
		class = c(removed_class, "gridpattern_unknown_placeholder"),
		type = type,
		call = NULL
	)
}

#' Fetch a placeholder image of the correct size and return as an array
#'
#' @inheritParams create_gradient_as_array
#'
#' @return RGBA array
#'
#' @noRd
fetch_placeholder_array <- function(width, height, params, legend) {
	assert_suggested("magick", "placeholder")

	if (legend) {
		img <- magick::image_blank(width, height)
		return(convert_img_to_array(img))
	}

	# an unset `pattern_type` was already filled in with the "bear" default
	placeholder_type <- params$pattern_type
	if (is.factor(placeholder_type)) {
		placeholder_type <- as.character(placeholder_type)
	}
	img <- fetch_placeholder_img(width = width, height = height, type = placeholder_type)

	convert_img_to_array(img)
}
