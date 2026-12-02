test_that("hex patterns work as expected", {
	phh <- function(...) print.pattern_hex(pattern_hex(...))

	verify_output("../text_diagrams/hex.txt", phh("hex_skew", 3L, nrow = 7, ncol = 9))
	verify_output("../text_diagrams/hex1_1.txt", phh("hex", 1L, nrow = 7, ncol = 9))
	verify_output("../text_diagrams/hex1_2.txt", phh("hex", NULL, nrow = 7, ncol = 9))
	verify_output("../text_diagrams/hex2_2.txt", phh("hex2", 2L, nrow = 7, ncol = 9))
	verify_output("../text_diagrams/hex2_4.txt", phh("hex", 4L, nrow = 9, ncol = 9))
	verify_output("../text_diagrams/hex3_2.txt", phh("hex3", 2L, nrow = 9, ncol = 9))
	verify_output("../text_diagrams/hex3_7.txt", phh("hex", 7L, nrow = 9, ncol = 9))
	verify_output("../text_diagrams/hex_skew_5.txt", phh("hex", 5L, nrow = 9, ncol = 9))
})

test_that("hex patterns are stable around their center", {
	# the neighborhood of the center element shouldn't depend on the size of the matrix
	# (the center row is an odd row since the even rows are offset to the left)
	center <- function(m, k = 3L) {
		i <- nrow(m) %/% 2L + 1L
		i <- i - (i %% 2L == 0L)
		unclass(m)[i + -k:k, ncol(m) %/% 2L + 1L + -k:k]
	}
	cases <- list(
		list("hex_skew", 5L),
		list("hex1", 2L),
		list("hex1", 3L),
		list("hex2", 2L),
		list("hex2", 4L),
		list("hex3", 2L),
		list("hex3", 7L)
	)
	for (case in cases) {
		ref <- center(pattern_hex(case[[1L]], case[[2L]], nrow = 41L, ncol = 41L))
		expect_equal(ref[4L, 4L], 1L, info = case[[1L]])
		for (nrow in c(9L, 10L, 11L, 13L, 14L, 15L)) {
			for (ncol in c(7L, 8L, 13L)) {
				m <- pattern_hex(case[[1L]], case[[2L]], nrow = nrow, ncol = ncol)
				expect_identical(center(m), ref, info = paste(case[[1L]], nrow, ncol))
			}
		}
	}
})
