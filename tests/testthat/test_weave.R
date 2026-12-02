test_that("weaves work as expected", {
	pww <- function(...) print.pattern_weave(pattern_weave(...))

	expect_error(pattern_weave("foobar"), "Don't know weave type foobar")

	# irregular mat
	verify_output("../text_diagrams/plain.txt", pww("plain", nrow = 7, ncol = 9))
	verify_output("../text_diagrams/basket.txt", pww("basket", nrow = 7, ncol = 9))
	verify_output("../text_diagrams/matt.txt", pww("matt", 3, nrow = 7, ncol = 9))
	verify_output("../text_diagrams/matt_21.txt", pww("matt", "2/1", nrow = 7, ncol = 9))
	verify_output("../text_diagrams/matt3221.txt", pww("matt", "3/2*2/1", nrow = 15, ncol = 9))
	verify_output(
		"../text_diagrams/matt_irregular.txt",
		pww("matt_irregular", "3/2(4+2)", nrow = 7, ncol = 9)
	)
	verify_output("../text_diagrams/rib_warp", pww("rib_warp", "2/1", nrow = 7, ncol = 9))
	verify_output("../text_diagrams/rib_warp.txt", pww("rib_warp", "2", nrow = 7, ncol = 9))

	# elongated twill
	verify_output("../text_diagrams/satin_5.txt", pww("satin", "5", nrow = 7, ncol = 9))
	verify_output("../text_diagrams/twill_3.txt", pww("twill", 3L, nrow = 7, ncol = 9))
	verify_output(
		"../text_diagrams/twill_212.txt",
		pww("twill_elongated", "2/1(2)", nrow = 7, ncol = 9)
	)
	verify_output("../text_diagrams/twill_22.txt", pww("twill", "2/2", nrow = 7, ncol = 9))
	verify_output("../text_diagrams/twill_13.txt", pww("twill", "1/3", nrow = 7, ncol = 9))
	verify_output(
		"../text_diagrams/twill_22_zigzag.txt",
		pww("twill_zigzag", "2/2", nrow = 15, ncol = 9)
	)
	verify_output(
		"../text_diagrams/twill_13_herringbone.txt",
		pww("twill_herringbone", "1/3", nrow = 15, ncol = 9)
	)
	verify_output("../text_diagrams/twill3221.txt", pww("twill", "3/2*2/1", nrow = 15, ncol = 9))
})

test_that("weave patterns are stable around their center", {
	# the neighborhood of the center element shouldn't depend on the size of the matrix
	center <- function(m, k = 3L) {
		unclass(m)[nrow(m) %/% 2L + 1L + -k:k, ncol(m) %/% 2L + 1L + -k:k]
	}
	cases <- list(
		list("plain", NULL),
		list("basket", NULL),
		list("matt", "3/2*2/1"),
		list("matt_irregular", NULL),
		list("rib_warp", "2/1"),
		list("satin", 7L),
		list("twill", "2/2"),
		list("twill_elongated", NULL),
		list("twill_zigzag", NULL),
		list("twill_herringbone", NULL)
	)
	for (case in cases) {
		ref <- center(pattern_weave(case[[1L]], case[[2L]], nrow = 41L, ncol = 41L))
		expect_equal(ref[4L, 4L], TRUE, info = case[[1L]])
		for (nrow in c(7L, 10L, 15L)) {
			for (ncol in c(7L, 8L, 13L)) {
				m <- pattern_weave(case[[1L]], case[[2L]], nrow = nrow, ncol = ncol)
				expect_identical(center(m), ref, info = paste(case[[1L]], nrow, ncol))
			}
		}
	}
})
