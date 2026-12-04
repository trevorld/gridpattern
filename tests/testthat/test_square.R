test_that("square patterns work as expected", {
	pss <- function(...) print.pattern_square(pattern_square(...))

	expect_error(pattern_square("foobar"), "Don't recognize square pattern type foobar")

	verify_output("../text_diagrams/diagonal.txt", pss("diagonal", nrow = 7, ncol = 9))
	verify_output("../text_diagrams/diagonal_1.txt", pss("diagonal", 1L, nrow = 7, ncol = 9))
	verify_output("../text_diagrams/diagonal_skew.txt", pss("diagonal_skew", nrow = 7, ncol = 9))
	verify_output("../text_diagrams/horizontal.txt", pss("horizontal", nrow = 7, ncol = 9))
	verify_output("../text_diagrams/square_twill.txt", pss("twill", nrow = 7, ncol = 9))
	verify_output("../text_diagrams/vertical.txt", pss("vertical", nrow = 7, ncol = 9))
	verify_output(
		"../text_diagrams/square_1122.txt",
		pss("square_tiling", "1122", nrow = 7, ncol = 9)
	)
	verify_output("../text_diagrams/square_3.txt", pss("square", NULL, nrow = 7, ncol = 9))
	verify_output(
		"../text_diagrams/square_tiling_3.txt",
		pss("square_tiling", NULL, nrow = 7, ncol = 9)
	)
	verify_output("../text_diagrams/square_4.txt", pss("square", 4L, nrow = 7, ncol = 9))
	verify_output("../text_diagrams/square_5.txt", pss("square", 5L, nrow = 7, ncol = 9))
})

test_that("square patterns are stable around their center", {
	# the neighborhood of the center element shouldn't depend on the size of the matrix
	center <- function(m, k = 3L) {
		unclass(m)[nrow(m) %/% 2L + 1L + -k:k, ncol(m) %/% 2L + 1L + -k:k]
	}
	cases <- list(
		list("diagonal", 2L, 1L),
		list("diagonal", 5L, 1L),
		list("diagonal_skew", 3L, 1L),
		list("horizontal", 3L, 1L),
		list("vertical", 4L, 1L),
		list("square", 2L, 1L),
		list("square", 5L, 1L),
		list("square_tiling", 3L, 1L),
		list("square_tiling", 4L, 1L),
		list("square_tiling", "1231", 1L)
	)
	for (case in cases) {
		ref <- center(pattern_square(case[[1L]], case[[2L]], nrow = 41L, ncol = 41L))
		expect_equal(ref[4L, 4L], case[[3L]], info = case[[1L]])
		for (nrow in c(7L, 10L, 15L)) {
			for (ncol in c(7L, 8L, 13L)) {
				m <- pattern_square(case[[1L]], case[[2L]], nrow = nrow, ncol = ncol)
				expect_identical(center(m), ref, info = paste(case[[1L]], nrow, ncol))
			}
		}
	}
})

test_that("pattern matrices are integer matrices and reject zero elements", {
	for (type in c(names_square, "twill")) {
		m <- pattern_square(type, nrow = 7, ncol = 9)
		expect_type(m, "integer")
		expect_identical(m, pattern_square(type, nrow = 7L, ncol = 9L), info = type)
		expect_identical(dim(pattern_square(type, nrow = 2L, ncol = 2L)), c(2L, 2L), info = type)
	}
	for (type in c("hex_skew", "hex1", "hex2", "hex3")) {
		m <- pattern_hex(type, 2L, nrow = 7, ncol = 9)
		expect_type(m, "integer")
		expect_identical(m, pattern_hex(type, 2L, nrow = 7L, ncol = 9L), info = type)
	}
	for (type in c("diagonal", "diagonal_skew", "horizontal", "vertical")) {
		expect_error(pattern_square(type, 0L), "n >= 1L")
	}
	expect_error(pattern_hex("hex_skew", 0L), "n >= 1L")
	# a "square_tiling" arranges one to four elements ("square" falls back on "diagonal" for more)
	for (type in c("square", "square_tiling")) {
		expect_error(pattern_square(type, 0L), "one to four elements")
	}
	expect_error(pattern_square("square_tiling", 5L), "one to four elements")
	expect_identical(
		unclass(pattern_square("square", 5L, 3L, 3L)),
		unclass(pattern_square("diagonal", 5L, 3L, 3L))
	)
	# matrices with no rows and / or no columns
	for (dims in list(c(0L, 0L), c(0L, 3L), c(3L, 0L))) {
		for (type in c(names_square, names_weave)) {
			m <- pattern_square(type, nrow = dims[1L], ncol = dims[2L])
			expect_type(m, "integer")
			expect_identical(dim(m), dims, info = type)
			expect_no_warning(capture.output(print(m)))
		}
		for (type in names_hex) {
			subtype <- switch(type, hex2 = 4L, hex3 = 7L, 3L)
			m <- pattern_hex(type, subtype, nrow = dims[1L], ncol = dims[2L])
			expect_type(m, "integer")
			expect_identical(dim(m), dims, info = type)
			expect_no_warning(capture.output(print(m)))
		}
		for (type in names_weave) {
			m <- pattern_weave(type, nrow = dims[1L], ncol = dims[2L])
			expect_type(m, "logical")
			expect_identical(dim(m), dims, info = type)
			expect_no_warning(capture.output(print(m)))
		}
	}
	# "horizontal" and "vertical" are centered whatever the size
	expect_equal(unclass(pattern_square("horizontal", 3L, nrow = 2L, ncol = 5L))[2L, 3L], 1L)
	expect_equal(unclass(pattern_square("vertical", 3L, nrow = 5L, ncol = 2L))[3L, 2L], 1L)
})

test_that("the top row of a \"square_tiling\" tile is on the center row (and every other row from it)", {
	# the "elongated_triangular" polygon tiling needs its squares (elements 1 and 2)
	# on the odd rows of the "elongated_triangle" grid and its triangles on the even rows
	# (the center row of a "hex" or "elongated_triangle" grid is always an odd row)
	for (nrow in c(1L, 5L, 9L, 13L)) {
		for (ncol in c(1L, 4L, 7L)) {
			m <- unclass(pattern_square("square_tiling", "1234", nrow = nrow, ncol = ncol))
			odd <- seq.int(1L, nrow, 2L)
			expect_true(all(m[odd, ] %in% 1:2), info = paste(nrow, ncol))
			expect_true(all(m[-odd, ] %in% 3:4), info = paste(nrow, ncol))
		}
	}
})
