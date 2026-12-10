#' Register patterns
#'
#' `register_pattern()` registers a pattern so it can be used by
#' [grid.pattern()] / [patternGrob()] (and `{ggpattern}`).
#' `unregister_pattern()` removes a pattern previously registered by the same owner
#' (as determined by `env`); it never removes patterns registered by other packages
#' or the builtin `{gridpattern}` patterns.
#'
#' Each pattern is \dQuote{owned} by either the package that registered it
#' or by the user (if registered from the global environment e.g. in a script or at the console).
#' Patterns may always be referred to by their qualified name
#' `"owner::name"` e.g. `"gridpattern::stripe"`, `"pkg::name"`, or `"R_GlobalEnv::name"`.
#' A bare pattern name like `"stripe"` is resolved as follows:
#'
#' 1. If the user has set a preference with [prefer_pattern()] then the preferred pattern.
#' 2. If exactly one owner (the user, `{gridpattern}`, or a loaded package) has a pattern with that name
#'    then that pattern.
#'    Patterns set by the user with the (legacy) `ggpattern_geometry_funcs` / `ggpattern_array_funcs` options
#'    are owned by the user.
#'    If the user has more than one pattern with that name (from `register_pattern()` and/or the options)
#'    an error is thrown asking them to remove all but one of them
#'    (since they share the same qualified name `"R_GlobalEnv::name"` a preference can't choose between them).
#' 3. Otherwise there is a conflict and an error is thrown, asking for either a qualified `"owner::name"`
#'    or a [prefer_pattern()] preference.
#'    In particular, a user pattern with the same name as a builtin `{gridpattern}` pattern
#'    does not mask the builtin pattern without a preference.
#'
#' [conflicting_patterns()] lists the patterns whose bare names are shared by more than one pattern.
#'
#' [patternGrob()] resolves the pattern name when the grob is created (if the pattern is registered)
#' so redrawing the grob (e.g. when resizing an interactive graphics device)
#' still works even if the pattern is later unregistered or conflicted
#' (e.g. by [local_pattern()] going out of scope).
#' Changing the grob's pattern with [grid::editGrob()] resolves the new pattern name when drawn.
#'
#' Packages should register their patterns in their `.onLoad()` function.
#' We recommend wrapping the registration in [rlang::on_package_load()]
#' so the pattern is registered whenever `{gridpattern}` is loaded
#' (allowing `{gridpattern}` to be in `Suggests` and surviving `{gridpattern}` being reloaded).
#' Since a `Suggests` version requirement isn't enforced when installing or loading packages,
#' also check that the installed `{gridpattern}` has `register_pattern()`
#' (and otherwise fall back to setting the legacy `ggpattern_geometry_funcs` option):
#'
#' ```r
#' .onLoad <- function(libname, pkgname) {
#'   rlang::on_package_load("gridpattern", {
#'     if (exists("register_pattern", envir = asNamespace("gridpattern"), inherits = FALSE)) {
#'       gridpattern::register_pattern("brick", create_pattern_brick)
#'     } else {
#'       funcs <- getOption("ggpattern_geometry_funcs", list())
#'       funcs[["brick"]] <- create_pattern_brick
#'       options(ggpattern_geometry_funcs = funcs)
#'     }
#'   })
#' }
#' ```
#'
#' Package code that relies on a particular pattern should use its qualified name
#' (e.g. `"gridpattern::stripe"`) since other packages (or users) may register patterns
#' with the same bare name.
#'
#' @param name Pattern name.  Must not contain `":"`.
#' @param fn Pattern function.  Its required signature depends on `kind`:
#'        \describe{
#'          \item{geometry}{`function(params, boundary_df, aspect_ratio, legend)`
#'            returning a grid grob that lies within the boundary
#'            (e.g. clipped to it).
#'            `params` is a list of (prefixed) pattern parameters e.g. `params$pattern_fill`,
#'            `boundary_df` is a data frame with `x`, `y`, and `id` columns
#'            describing the boundary polygon(s) in \dQuote{npc} coordinates,
#'            `aspect_ratio` is the (best guess) aspect ratio of the viewport, and
#'            `legend` is a logical value of whether the pattern is being drawn in a legend key
#'            (e.g. by `{ggpattern}`; see the `legend` argument of [patternGrob()]).}
#'          \item{array}{`function(width, height, params, legend)`
#'            returning a 3D array of RGBA values (all values in the range \[0, 1\])
#'            which `{gridpattern}` will mask to the boundary.
#'            `width` and `height` are the dimensions (in pixels) of the boundary's bounding box
#'            and `params` and `legend` are as for geometry patterns.}
#'        }
#'        See the \dQuote{Developing Patterns} vignette
#'        `vignette("developing-patterns", package = "gridpattern")`
#'        for more details and examples.
#' @param kind Either `"geometry"` or `"array"`.
#' @param defaults A named list of pattern-specific default parameter values
#'                 e.g. `list(pattern_type = "running", pattern_spacing = 0.1)`.
#'                 Names are used as-is and must be `pattern_` prefixed unless listed in `unprefixed`.
#'                 Values may be constants or functions of the form `function(params, gp)`
#'                 where `params` is the list of pattern parameters filled in so far
#'                 and `gp` is the grob's [grid::gpar()] object
#'                 e.g. `list(pattern_amplitude = function(params, gp) 0.5 * params$pattern_spacing)`
#'                 or `list(pattern_size = function(params, gp) gp$fontsize %||% 12)`.
#'                 These replace the generic defaults for parameters that weren't supplied.
#'                 The remaining generic defaults are filled in first and then these in the order given
#'                 so a function default may use any generic parameter and any earlier pattern-specific default.
#'                 Defaults are always computed from the parameters as drawn in the plot
#'                 (any legend key zoom of `key_scaling` is applied afterwards)
#'                 e.g. `list(pattern_spacing = 0.025, pattern_key_scale_factor = function(params, gp) min(1, 0.025 / params$pattern_spacing))`
#'                 zooms out a legend key more for larger spacings.
#'                 With `{ggpattern}` (>= 1.4.0) these also apply to any `pattern_` aesthetic
#'                 the user doesn't map or set (`{ggpattern}` passes unset aesthetics as `NaN`).
#'                 `{ggpattern}` 1.3.1 and earlier supply their own defaults for most `pattern_` aesthetics
#'                 so with them these mainly apply with [grid.pattern()] / [patternGrob()].
#'                 Unprefixed `{ggplot2}` aesthetics (see `unprefixed`) such as `fill`
#'                 may be set by the geom's own defaults so their defaults may not apply with `{ggpattern}`.
#' @param unprefixed A character vector of parameter names without the `pattern_` prefix
#'                   that the pattern reads so that `defaults` may set them.
#'                   The usual case is a plain `{ggplot2}` aesthetic that `{ggpattern}` passes
#'                   to pattern functions alongside the `pattern_` aesthetics
#'                   e.g. `defaults = list(fill = "black"), unprefixed = "fill"`
#'                   lets a pattern that reads `params$fill` under `{ggpattern}`
#'                   also work with [grid.pattern()].
#'                   Since such patterns are rare any other unprefixed name
#'                   (e.g. `fill` or `spacing` instead of `pattern_fill` or `pattern_spacing`)
#'                   is an error of class `"gridpattern_error_unprefixed_defaults"`.
#' @param key_scaling A named numeric vector of the parameters that a numeric `legend` key
#'                    (see [patternGrob()]) zooms by `pattern_key_scale_factor`
#'                    if `pattern_units` isn't \dQuote{snpc}
#'                    (\dQuote{snpc} lengths are instead zoomed by the larger legend viewport).
#'                    Each value is the power of `pattern_key_scale_factor` the parameter is multiplied by:
#'                    `1` for a length in `pattern_units` units and `-1` for an inverse length
#'                    e.g. the "wave" pattern uses
#'                    `c(pattern_spacing = 1, pattern_xoffset = 1, pattern_yoffset = 1, pattern_amplitude = 1, pattern_frequency = -1)`.
#'                    This is the complete set of zoomed parameters (it replaces rather than adds to the default)
#'                    so leave out `pattern_spacing`, `pattern_xoffset`, or `pattern_yoffset`
#'                    if the pattern doesn't use them as lengths.
#'                    Applies to both supplied and default parameter values
#'                    after all the defaults are filled in.
#'                    Names must be `pattern_` prefixed unless listed in `unprefixed`.
#' @param env The environment used to determine the \dQuote{owner} of the pattern.
#'            If writing a function that registers patterns on behalf of its caller
#'            add an `env = rlang::caller_env()` argument to that function and pass it on.
#' @section Conditions:
#' If a pattern newly registered by the user (i.e. not by a package) shares its name with another pattern
#' `register_pattern()` gives a message of class `"gridpattern_pattern_conflict"`
#' with the field `pattern` (the bare pattern name) saying which pattern it conflicts with
#' (or is masked by, if another pattern with that name is preferred).
#' It can be muffled by e.g. `suppressMessages(expr, classes = "gridpattern_pattern_conflict")`.
#' The errors thrown when such a conflicting name is later used are described in [prefer_pattern()].
#' @return `register_pattern()` and `unregister_pattern()` invisibly return the
#'         previous registration (a list) or `NULL` if there wasn't one.
#' @seealso [registered_patterns()] and [has_pattern()] to list available patterns.
#'          [local_pattern()] to temporarily register a pattern.
#'          [prefer_pattern()] and [conflicting_patterns()] to resolve pattern name conflicts.
#' @examples
#' create_pattern_polygon <- function(params, boundary_df, aspect_ratio, legend = FALSE) {
#'   grid::polygonGrob(boundary_df$x, boundary_df$y, boundary_df$id,
#'                     gp = grid::gpar(fill = params$pattern_fill))
#' }
#' x_hex <- 0.5 + 0.5 * cos(seq(2 * pi / 4, by = 2 * pi / 6, length.out = 6))
#' y_hex <- 0.5 + 0.5 * sin(seq(2 * pi / 4, by = 2 * pi / 6, length.out = 6))
#' # don't clobber (nor conflict with) any pre-existing "polygon" pattern
#' if (!has_registered_pattern("polygon")) {
#'   register_pattern("polygon", create_pattern_polygon)
#'   grid::grid.newpage()
#'   grid.pattern("polygon", x_hex, y_hex, fill = "blue")
#'   unregister_pattern("polygon")
#' }
#' @export
register_pattern <- function(
	name,
	fn,
	kind = c("geometry", "array"),
	defaults = list(),
	unprefixed = character(),
	key_scaling = c(pattern_spacing = 1, pattern_xoffset = 1, pattern_yoffset = 1),
	env = caller_env()
) {
	assert_pattern_name(name)
	if (!is.function(fn)) {
		abort("`fn` must be a function.")
	}
	kind <- match.arg(kind)
	defaults <- validate_defaults(defaults, unprefixed)
	key_scaling <- validate_key_scaling(key_scaling, unprefixed)
	owner <- registration_owner(env)
	key <- pattern_key(owner, name)
	old <- pattern_registry[[key]]
	if (owner == USER_OWNER && is.null(old)) {
		inform_conflict(name)
	}
	assign(
		key,
		pattern_entry(name, owner, kind, fn, defaults = defaults, key_scaling = key_scaling),
		envir = pattern_registry
	)
	invisible(old)
}

#' @rdname register_pattern
#' @export
unregister_pattern <- function(name, env = caller_env()) {
	assert_pattern_name(name)
	key <- pattern_key(registration_owner(env), name)
	old <- pattern_registry[[key]]
	rlang::env_unbind(pattern_registry, key)
	invisible(old)
}

#' List available patterns
#'
#' `registered_patterns()` returns a data frame of all available patterns
#' i.e. those of `{gridpattern}`, the user, and loaded packages
#' (it never loads any packages and neither does `has_registered_pattern()`).
#' `has_pattern()` returns whether pattern names currently resolve to a pattern
#' i.e. whether [grid.pattern()] / [patternGrob()] could use them.
#' `has_registered_pattern()` returns whether pattern names are taken
#' i.e. whether `registered_patterns()` lists a pattern with that name
#' (for a bare name owned by anyone and for a qualified name owned by that owner)
#' even if the name doesn't resolve (e.g. because of a conflict).
#' Use `has_registered_pattern()` (not `has_pattern()`) to check that registering a pattern
#' won't clobber (nor conflict with) a pre-existing pattern.
#' See [register_pattern()] for how bare pattern names are resolved.
#'
#' @param pattern A character vector of bare pattern names `"name"` and/or
#'                qualified pattern names `"owner::name"`.
#'                For `has_pattern()` a qualified name `"pkg::name"`
#'                (or a bare name preferred to a pattern of `{pkg}`, see [prefer_pattern()])
#'                loads `{pkg}`'s namespace (if installed and not yet loaded)
#'                so it may register its patterns (like `pkg::fn` does).
#' @return `registered_patterns()` returns `r r2i_registered_patterns_df`
#'         `has_pattern()` and `has_registered_pattern()` return a logical vector
#'         the same length as `pattern`.
#'         For `has_pattern()` a bare name with an unresolved conflict (see [conflicting_patterns()])
#'         returns `FALSE` as does a user's qualified name `"R_GlobalEnv::name"`
#'         if the user has more than one pattern with that name
#'         (only possible via the legacy `ggpattern_geometry_funcs` / `ggpattern_array_funcs` options)
#'         but for `has_registered_pattern()` both return `TRUE`.
#' @seealso [register_pattern()] to register patterns.
#' @examples
#' head(registered_patterns())
#' has_pattern(c("stripe", "gridpattern::stripe", "polygon"))
#' has_registered_pattern(c("stripe", "gridpattern::stripe", "polygon"))
#'
#' create_pattern_polygon <- function(params, boundary_df, aspect_ratio, legend = FALSE) {
#'   grid::polygonGrob(boundary_df$x, boundary_df$y, boundary_df$id,
#'                     gp = grid::gpar(fill = params$pattern_fill))
#' }
#' # don't clobber (nor conflict with) any pre-existing "polygon" pattern
#' run_example <- !has_registered_pattern("polygon")
#' if (run_example) {
#'   register_pattern("polygon", create_pattern_polygon)
#'   print(subset(registered_patterns(), name == "polygon"))
#' }
#' if (run_example) {
#'   print(has_pattern("polygon"))
#' }
#' if (run_example) {
#'   unregister_pattern("polygon")
#' }
#' @export
registered_patterns <- function() {
	entries <- c(registry_entries(), option_entries())
	field <- function(f) vapply(entries, `[[`, character(1L), f)
	df <- data.frame(
		name = field("name"),
		owner = field("owner"),
		kind = field("kind"),
		source = field("source")
	)
	# resolve each name once (without loading any namespaces of preferred patterns
	# which would register patterns missing from `entries`)
	active <- lapply(rlang::set_names(unique(df$name)), function(name) {
		tryCatch(resolve_pattern(name, load = FALSE), error = function(e) NULL)
	})
	df$active <- vapply(
		seq_along(entries),
		function(i) identical(active[[df$name[i]]], entries[[i]]),
		logical(1L)
	)
	df <- df[order(tolower(df$name), df$owner != "gridpattern", df$owner, df$source), ]
	rownames(df) <- NULL
	df
}

#' @rdname registered_patterns
#' @export
has_pattern <- function(pattern) {
	if (!is.character(pattern)) {
		abort("`pattern` must be a character vector.")
	}
	vapply(
		pattern,
		function(p) !is.null(tryCatch(resolve_pattern(p), error = function(e) NULL)),
		logical(1L),
		USE.NAMES = FALSE
	)
}

#' @rdname registered_patterns
#' @export
has_registered_pattern <- function(pattern) {
	if (!is.character(pattern)) {
		abort("`pattern` must be a character vector.")
	}
	vapply(pattern, is_registered_pattern, logical(1L), USE.NAMES = FALSE)
}

is_registered_pattern <- function(pattern) {
	if (is.na(pattern) || !grepl(PATTERN_NAME_REGEX, pattern)) {
		return(FALSE)
	}
	name <- bare_name(pattern)
	if (name == pattern) {
		return(length(registry_entries(name)) > 0L || length(option_entries(name)) > 0L)
	}
	if (owner_name(pattern) == USER_OWNER) {
		length(user_entries(name)) > 0L
	} else {
		# like `registered_patterns()` doesn't load the owner's namespace
		!is.null(lookup_qualified_pattern(pattern, load = FALSE))
	}
}

#' Temporarily register a pattern or set a preference
#'
#' `local_pattern()` registers a pattern (see [register_pattern()])
#' until the current function (or test, see `.local_envir`) exits
#' and then restores the previous registration (if any).
#' `local_prefer_pattern()` sets pattern preferences (see [prefer_pattern()])
#' until the current function (or test) exits
#' and then restores the previous preferences (if any) for those bare pattern names.
#' Both require the suggested `{withr}` package.
#'
#' Like [register_pattern()] the owner of the pattern registered by `local_pattern()`
#' is determined by `env`.
#' In particular, since `{testthat}` evaluates a package's tests in an environment
#' that inherits from the package namespace,
#' `local_pattern("name", fn)` in a package's tests registers `"pkg::name"`
#' (use `env = globalenv()` to register `"R_GlobalEnv::name"` instead).
#' In package tests prefer referring to the pattern by its qualified name `"pkg::name"`
#' (which doesn't depend on preferences nor on which other packages are loaded)
#' and only use `prefer = TRUE` when bare names must resolve to your pattern
#' (e.g. to test code that uses bare names or to deliberately shadow a builtin pattern).
#'
#' @inheritParams register_pattern
#' @inheritParams prefer_pattern
#' @param prefer If `TRUE` also prefer the registered pattern (see [prefer_pattern()])
#'               until `.local_envir` exits.
#' @param pattern The qualified names `"owner::name"` of the preferred patterns
#'                (see [prefer_pattern()]).
#' @param .local_envir The environment whose exit should undo the registration (or preferences).
#' @return `local_pattern()` invisibly returns the
#'         previous registration (a list) or `NULL` if there wasn't one.
#'         `local_prefer_pattern()` invisibly returns a character vector of the
#'         qualified names of the previous preferences (`character(0)` if there weren't any).
#' @seealso [register_pattern()] to (permanently) register patterns and
#'          [prefer_pattern()] to (permanently) set preferences.
#' @examples
#' create_pattern_polygon <- function(params, boundary_df, aspect_ratio, legend = FALSE) {
#'   grid::polygonGrob(boundary_df$x, boundary_df$y, boundary_df$id,
#'                     gp = grid::gpar(fill = params$pattern_fill))
#' }
#' x_hex <- 0.5 + 0.5 * cos(seq(2 * pi / 4, by = 2 * pi / 6, length.out = 6))
#' y_hex <- 0.5 + 0.5 * sin(seq(2 * pi / 4, by = 2 * pi / 6, length.out = 6))
#' draw_polygon <- function() {
#'   local_pattern("polygon", create_pattern_polygon)
#'   grid::grid.newpage()
#'   grid.pattern("polygon", x_hex, y_hex, fill = "red")
#' }
#' # skip if there is already a "polygon" pattern (which could conflict with ours)
#' if (requireNamespace("withr", quietly = TRUE) && !has_registered_pattern("polygon")) {
#'   draw_polygon()
#' }
#' print(has_pattern("polygon"))
#'
#' # temporarily prefer the user's "fill" pattern over the builtin "fill" pattern
#' draw_fill <- function() {
#'   local_pattern("fill", create_pattern_polygon, env = globalenv(), prefer = TRUE)
#'   grid::grid.newpage()
#'   grid.pattern("fill", x_hex, y_hex, fill = "blue")
#' }
#' # skip if the user already has a "fill" pattern
#' # (one set by the legacy `ggpattern_geometry_funcs` option would conflict with ours)
#' if (
#'   requireNamespace("withr", quietly = TRUE) &&
#'     !has_registered_pattern("R_GlobalEnv::fill")
#' ) {
#'   draw_fill()
#' }
#' @export
local_pattern <- function(
	name,
	fn,
	kind = c("geometry", "array"),
	defaults = list(),
	unprefixed = character(),
	key_scaling = c(pattern_spacing = 1, pattern_xoffset = 1, pattern_yoffset = 1),
	env = caller_env(),
	prefer = FALSE,
	.local_envir = parent.frame()
) {
	rlang::check_installed("withr", "to use `local_pattern()`.")
	if (!rlang::is_bool(prefer)) {
		abort("`prefer` must be `TRUE` or `FALSE`.")
	}
	assert_pattern_name(name)
	key <- pattern_key(registration_owner(env), name)
	registered <- FALSE
	if (prefer) {
		# prefer before registering so no conflict message
		old_preference <- prefer_pattern(key, must_exist = FALSE)
		# don't leave the preference behind if registration fails (or is interrupted)
		on.exit(if (!registered) restore_preferences(name, old_preference), add = TRUE)
	}
	old <- register_pattern(
		name,
		fn,
		kind = kind,
		defaults = defaults,
		unprefixed = unprefixed,
		key_scaling = key_scaling,
		env = env
	)
	registered <- TRUE
	if (prefer) {
		withr::defer(restore_preferences(name, old_preference), envir = .local_envir)
	}
	withr::defer(restore_pattern(key, old), envir = .local_envir)
	invisible(old)
}

# restores registration `old` (possibly `NULL`) for `key`
restore_pattern <- function(key, old) {
	if (is.null(old)) {
		rlang::env_unbind(pattern_registry, key)
	} else {
		assign(key, old, envir = pattern_registry)
	}
	invisible(NULL)
}

#' @rdname local_pattern
#' @export
local_prefer_pattern <- function(pattern, must_exist = NA, .local_envir = parent.frame()) {
	rlang::check_installed("withr", "to use `local_prefer_pattern()`.")
	old <- prefer_pattern(pattern, must_exist = must_exist) # validates `pattern`
	if (length(pattern)) {
		names <- unique(bare_name(pattern))
		withr::defer(restore_preferences(names, old), envir = .local_envir)
	}
	invisible(old)
}

# restores the preferences for bare pattern names `names` to
# the qualified names `old` (the previous preferences for those names)
restore_preferences <- function(names, old) {
	rlang::env_unbind(pattern_preferences, names)
	for (key in old) {
		assign(bare_name(key), owner_name(key), envir = pattern_preferences)
	}
	invisible(NULL)
}

#' Resolve pattern name conflicts
#'
#' `prefer_pattern()` sets which pattern a bare pattern name resolves to,
#' taking priority over all other patterns with that name.
#' `unprefer_pattern()` removes such preferences.
#' `conflicting_patterns()` returns the available patterns whose bare name is shared
#' by more than one pattern (see [register_pattern()] for how bare names are resolved).
#' Using such a bare name throws an error unless a preference has been set.
#' Like [registered_patterns()] it never loads any packages.
#'
#' `prefer_pattern()` and `unprefer_pattern()` are vectorized and return the previous preferences (if any)
#' so they may be used to temporarily change preferences:
#'
#' ```r
#' old <- prefer_pattern(new)
#' # ... use patterns ...
#' unprefer_pattern(new)
#' prefer_pattern(old) # does nothing if `old` is empty
#' ```
#'
#' [local_prefer_pattern()] does this automatically when the current function (or test) exits.
#'
#' Preferences only last for the current R session.
#' Users may put `prefer_pattern()` calls in their `.Rprofile` (or scripts)
#' to make them persistent
#' (use `must_exist = FALSE` in an `.Rprofile` to avoid loading the packages at startup).
#' A bare name with a preference for a pattern that isn't registered is an error
#' (but if its package isn't loaded it is loaded first).
#' Packages should not call `prefer_pattern()` and should instead
#' refer to patterns by their qualified name `"pkg::name"`
#' (although packages may use [local_prefer_pattern()] in their tests and examples
#' so bare names resolve to their patterns there).
#'
#' @param pattern A character vector.
#'                For `prefer_pattern()` the qualified names `"owner::name"` of the preferred patterns
#'                where `owner` is either the package that registered it
#'                (`"gridpattern"` for the builtin patterns) or `"R_GlobalEnv"`
#'                for patterns registered by the user
#'                e.g. `c("gridpattern::stripe", "R_GlobalEnv::wave")`.
#'                Can't contain more than one pattern with the same bare name.
#'                If length zero (e.g. `character(0)` or `NULL`) then `prefer_pattern()` does nothing.
#'                For `unprefer_pattern()` bare pattern names e.g. `"stripe"`
#'                (removes any preference for that name) and/or qualified names
#'                (only removes the preference if it is for that pattern).
#' @param must_exist What to do if a preferred pattern isn't (yet) registered.
#'                   If `TRUE` throw an error, if `NA` throw a warning, and if `FALSE` do nothing.
#'                   In all cases the preference is set (unless there is an error) and
#'                   takes effect once the pattern is registered e.g. once its package is loaded.
#'                   If `FALSE` the existence of the patterns isn't checked at all
#'                   (in particular their packages aren't loaded),
#'                   which is useful in an `.Rprofile`
#'                   or to prefer a user pattern before it is registered.
#'                   Otherwise the packages of the preferred patterns are loaded (if installed).
#'                   `must_exist` likewise controls what happens if the user has more than one
#'                   pattern with that name (only possible via the legacy
#'                   `ggpattern_geometry_funcs` / `ggpattern_array_funcs` options,
#'                   see [register_pattern()]) since a preference can't choose between them
#'                   (an error is thrown once the pattern is used).
#' @section Conditions:
#' The following errors are thrown when a pattern name can't be resolved to a pattern
#' e.g. by [patternGrob()] or [with_pattern()] (when their pattern grobs are drawn) or by `prefer_pattern(must_exist = TRUE)`.
#' They have classes so they can be caught (e.g. by [base::tryCatch()]):
#'
#' \describe{
#' \item{`"gridpattern_ambiguous_pattern"`}{The pattern name is registered by more than one owner
#'   (and none of them is preferred) or the user has more than one pattern with that name.
#'   It has the field `pattern` (the bare pattern name).}
#' \item{`"gridpattern_unknown_pattern"`}{No pattern with that name is registered
#'   or the pattern preferred for that name isn't registered.
#'   It has the field `pattern` (the name that couldn't be resolved,
#'   which for a missing preference is its qualified name `"owner::name"`).}
#' }
#' @return `prefer_pattern()` and `unprefer_pattern()` invisibly return a character vector of the
#'         qualified names of the previous preferences (for the bare names in `pattern`)
#'         that existed (`character(0)` if there weren't any).
#'         `conflicting_patterns()` returns (for just the conflicting patterns)
#'         `r r2i_registered_patterns_df`
#' @examples
#' create_pattern_polygon <- function(params, boundary_df, aspect_ratio, legend = FALSE) {
#'   grid::polygonGrob(boundary_df$x, boundary_df$y, boundary_df$id,
#'                     gp = grid::gpar(fill = params$pattern_fill))
#' }
#' x_hex <- 0.5 + 0.5 * cos(seq(2 * pi / 4, by = 2 * pi / 6, length.out = 6))
#' y_hex <- 0.5 + 0.5 * sin(seq(2 * pi / 4, by = 2 * pi / 6, length.out = 6))
#' # don't clobber any pre-existing user "fill" pattern
#' run_example <- !has_registered_pattern("R_GlobalEnv::fill")
#' if (run_example) {
#'   # temporarily remove any pre-existing "fill" preference
#'   old <- unprefer_pattern("fill")
#'   register_pattern("fill", create_pattern_polygon)
#' }
#'
#' if (run_example) {
#'   print(conflicting_patterns())
#' }
#'
#' if (run_example) {
#'   # bare "fill" is now ambiguous
#'   grid::grid.newpage()
#'   try(grid.pattern("fill", x_hex, y_hex))
#' }
#'
#' if (run_example) {
#'   # prefer the user's "fill" pattern over the builtin "fill" pattern
#'   prefer_pattern("R_GlobalEnv::fill")
#'   grid::grid.newpage()
#'   grid.pattern("fill", x_hex, y_hex, fill = "blue")
#' }
#'
#' if (run_example) {
#'   print(conflicting_patterns())
#' }
#'
#' if (run_example) {
#'   # remove the preference
#'   unprefer_pattern("fill")
#'   # remove "R_GlobalEnv::fill" (not "gridpattern::fill")
#'   unregister_pattern("fill")
#'   # restore any pre-existing preference
#'   prefer_pattern(old)
#' }
#' @export
prefer_pattern <- function(pattern, must_exist = NA) {
	if (!(isTRUE(must_exist) || isFALSE(must_exist) || identical(must_exist, NA))) {
		abort("`must_exist` must be `TRUE`, `FALSE`, or `NA`.")
	}
	if (length(pattern) == 0L) {
		return(invisible(character(0L)))
	}
	assert_pattern_names(
		pattern,
		QUALIFIED_REGEX,
		c(
			'`pattern` must be qualified names `"owner::name"`.',
			i = "Use `unprefer_pattern()` to remove a preference."
		)
	)
	pattern <- unique(pattern)
	names <- bare_name(pattern)
	if (anyDuplicated(names)) {
		name <- names[anyDuplicated(names)]
		abort(glue('Can\'t prefer more than one pattern named "{name}".'))
	}
	if (!isFALSE(must_exist)) {
		for (key in pattern) {
			check_preference(key, must_exist)
		}
	}
	old <- preferred_patterns(names)
	for (i in seq_along(pattern)) {
		assign(names[i], owner_name(pattern[i]), envir = pattern_preferences)
	}
	invisible(old)
}

# errors (`must_exist = TRUE`) or warns (`must_exist = NA`) if preferred pattern `key`
# isn't registered or if the user has more than one pattern with that name
check_preference <- function(key, must_exist) {
	if (owner_name(key) == USER_OWNER) {
		name <- bare_name(key)
		entries <- user_entries(name)
		if (length(entries) > 1L) {
			if (isTRUE(must_exist)) {
				abort_user_conflict(name, entries)
			} else {
				warn(user_conflict_message(name, entries))
			}
			return(invisible(NULL))
		}
		exists <- length(entries) == 1L
	} else {
		exists <- !is.null(lookup_qualified_pattern(key))
	}
	if (!exists) {
		if (isTRUE(must_exist)) {
			abort_unknown_pattern(key)
		} else {
			warn_unknown_preference(key)
		}
	}
	invisible(NULL)
}

warn_unknown_preference <- function(key) {
	owner <- owner_name(key)
	hint <- if (owner != USER_OWNER && !rlang::is_installed(owner)) {
		glue("{{{owner}}} isn't installed.")
	} else {
		"See `registered_patterns()` for available patterns."
	}
	warn(c(
		glue('Preferring pattern "{key}" which isn\'t registered (yet).'),
		i = hint,
		i = "Use `must_exist = FALSE` to silence this warning."
	))
}

#' @rdname prefer_pattern
#' @export
unprefer_pattern <- function(pattern) {
	if (is.character(pattern) && length(pattern) == 0L) {
		return(invisible(character(0L)))
	}
	assert_pattern_names(
		pattern,
		PATTERN_NAME_REGEX,
		'`pattern` must be bare names `"name"` or qualified names `"owner::name"`.'
	)
	names <- bare_name(pattern)
	old <- preferred_patterns(unique(names))
	for (i in seq_along(pattern)) {
		current <- preferred_patterns(names[i])
		# qualified names only remove a preference for that pattern
		if (length(current) && (names[i] == pattern[i] || current == pattern[i])) {
			rlang::env_unbind(pattern_preferences, names[i])
		}
	}
	invisible(old)
}

#' @rdname prefer_pattern
#' @export
conflicting_patterns <- function() {
	df <- registered_patterns()
	df <- df[df$name %in% df$name[duplicated(df$name)], ]
	rownames(df) <- NULL
	df
}

QUALIFIED_REGEX <- "^[^:]+::[^:]+$"
# a bare name `"name"` or a qualified name `"owner::name"`
PATTERN_NAME_REGEX <- "^([^:]+::)?[^:]+$"

assert_pattern_names <- function(pattern, regex, msg, call = caller_env()) {
	if (!is.character(pattern)) {
		abort(msg, call = call)
	}
	bad <- is.na(pattern) | !grepl(regex, pattern)
	if (any(bad)) {
		invalid <- paste(encodeString(pattern[bad], quote = '"'), collapse = ", ")
		abort(c(msg[1L], x = paste("Invalid:", invalid), msg[-1L]), call = call)
	}
	invisible(NULL)
}

# qualified names of the existing preferences for bare pattern names `names`
preferred_patterns <- function(names) {
	owners <- mget(names, envir = pattern_preferences, ifnotfound = NA_character_)
	owners <- unlist(owners, use.names = FALSE)
	pattern_key(owners, names)[!is.na(owners)]
}

pattern_registry <- new.env(parent = emptyenv())

# user preferences set by `prefer_pattern()`: bare pattern name -> owner
pattern_preferences <- new.env(parent = emptyenv())

USER_OWNER <- "R_GlobalEnv"

pattern_entry <- function(
	name,
	owner,
	kind,
	fn,
	source = "register_pattern",
	defaults = list(),
	key_scaling = DEFAULT_KEY_SCALING
) {
	list(
		name = name,
		owner = owner,
		kind = kind,
		fn = fn,
		source = source,
		defaults = defaults,
		key_scaling = key_scaling
	)
}

# validates `key_scaling` (a named numeric vector of powers of `pattern_key_scale_factor`)
validate_key_scaling <- function(key_scaling, unprefixed = character()) {
	if (length(key_scaling) == 0L) {
		return(rlang::set_names(numeric(), character()))
	}
	nms <- names(key_scaling)
	if (
		!is.numeric(key_scaling) ||
			any(!is.finite(key_scaling)) ||
			is.null(nms) ||
			any(is.na(nms) | !nzchar(nms)) ||
			anyDuplicated(nms)
	) {
		abort(
			"`key_scaling` must be a numeric vector of finite values with unique, non-empty names."
		)
	}
	# these are what decide the zoom (or aren't numbers)
	reserved <- intersect(nms, c("pattern", "pattern_units", "pattern_key_scale_factor"))
	if (length(reserved) > 0L) {
		abort(glue("`key_scaling` can't include {backticked(reserved)}."))
	}
	check_prefixed_names(nms, unprefixed, "key_scaling")
	key_scaling
}

# An unprefixed name is probably a forgotten `pattern_` prefix (e.g. `fill` instead of `pattern_fill`)
# unless the pattern really reads it e.g. a plain `{ggplot2}` aesthetic (then listed in `unprefixed`)
check_prefixed_names <- function(nms, unprefixed, arg) {
	bare <- nms[!startsWith(nms, "pattern_") & !(nms %in% unprefixed)]
	if (length(bare) > 0L) {
		abort(
			c(
				glue("`{arg}` has names without the `pattern_` prefix: {backticked(bare)}."),
				i = glue("Did you mean {backticked(paste0('pattern_', bare))}?"),
				i = "If the pattern really reads such unprefixed parameters list them in `unprefixed`."
			),
			class = glue("gridpattern_error_unprefixed_{arg}")
		)
	}
	invisible(NULL)
}

backticked <- function(x) paste0("`", x, "`", collapse = ", ")

# validates `defaults` (a named list; names are used as-is e.g. "pattern_fill" or "fill")
validate_defaults <- function(defaults, unprefixed = character()) {
	if (!is.list(defaults)) {
		abort("`defaults` must be a named list.")
	}
	if (!is.character(unprefixed)) {
		abort("`unprefixed` must be a character vector.")
	}
	if (length(defaults) == 0L) {
		return(list())
	}
	nms <- names(defaults)
	if (is.null(nms) || any(is.na(nms) | !nzchar(nms)) || anyDuplicated(nms)) {
		abort("`defaults` must be a list with unique, non-empty names.")
	}
	if ("pattern" %in% nms) {
		abort("`defaults` must not set `pattern` (it is always the resolved pattern name).")
	}
	check_prefixed_names(nms, unprefixed, "defaults")
	for (nm in nms) {
		value <- defaults[[nm]]
		if (is.function(value) && length(formals(value)) < 2L) {
			abort(glue("Function default `{nm}` must have the form `function(params, gp)`."))
		}
	}
	defaults
}

pattern_owner <- function(env) {
	top <- topenv(env)
	if (isNamespace(top)) {
		unname(getNamespaceName(top))
	} else {
		USER_OWNER
	}
}

assert_pattern_name <- function(name) {
	if (!rlang::is_string(name) || !nzchar(name)) {
		abort("`name` must be a non-empty string.")
	}
	if (grepl(":", name, fixed = TRUE)) {
		abort(c('`name` must not contain ":".', i = "The pattern owner is determined by `env`."))
	}
	invisible(NULL)
}

# the (non-builtin) owner of patterns (un)registered from `env`
registration_owner <- function(env) {
	owner <- pattern_owner(env)
	if (owner == "gridpattern") {
		abort(c(
			"Builtin {gridpattern} patterns can't be registered or unregistered.",
			i = "Is `env` the {gridpattern} namespace?"
		))
	}
	owner
}

inform_conflict <- function(name) {
	if (length(option_entries(name))) {
		inform(
			c(
				glue('Pattern "{name}" conflicts with a pattern set by `options()`.'),
				i = "Remove one of them (`prefer_pattern()` can't choose between them)."
			),
			class = "gridpattern_pattern_conflict",
			pattern = name
		)
	}
	preferred <- pattern_preferences[[name]]
	if (!is.null(preferred)) {
		if (preferred != USER_OWNER) {
			inform(
				glue('Pattern "{name}" is masked by preferred "{preferred}::{name}".'),
				class = "gridpattern_pattern_conflict",
				pattern = name
			)
		}
		return(invisible(NULL))
	}
	others <- Filter(function(e) e$owner != USER_OWNER, registry_entries(name))
	if (length(others)) {
		keys <- vapply(others, function(e) pattern_key(e$owner, e$name), character(1L))
		conflicts <- paste0('"', keys, '"', collapse = ", ")
		inform(
			c(
				glue('Pattern "{name}" conflicts with {conflicts}.'),
				i = glue(
					'Use `prefer_pattern("{USER_OWNER}::{name}")` to use your pattern by default.'
				)
			),
			class = "gridpattern_pattern_conflict",
			pattern = name
		)
	}
	invisible(NULL)
}

# qualified pattern name(s) "owner::name"
pattern_key <- function(owner, name) {
	paste0(owner, "::", name)
}

# bare pattern name(s) from (possibly) qualified pattern name(s)
bare_name <- function(pattern) {
	sub("^[^:]*::", "", pattern)
}

# owner of qualified pattern name(s) `pattern`
owner_name <- function(pattern) {
	sub("::.*$", "", pattern)
}

register_builtin_patterns <- function() {
	geometry <- list(
		aRtsy = create_pattern_aRtsy,
		circle = create_pattern_circle_via_sf,
		crosshatch = create_pattern_crosshatch_via_sf,
		fill = create_pattern_fill,
		gradient = create_pattern_gradient,
		hatch = create_pattern_hatch,
		line = create_pattern_line,
		none = create_pattern_none,
		pch = create_pattern_pch,
		polygon_tiling = create_pattern_polygon_tiling,
		regular_polygon = create_pattern_regular_polygon_via_sf,
		rose = create_pattern_rose,
		stripe = create_pattern_stripes_via_sf,
		text = create_pattern_text,
		wave = create_pattern_wave_via_sf,
		weave = create_pattern_weave_via_sf
	)
	array <- list(
		ambient = create_pattern_ambient,
		image = img_read_as_array_wrapper,
		magick = create_magick_pattern_as_array,
		placeholder = fetch_placeholder_array,
		plasma = create_magick_plasma_as_array
	)
	fns <- list(geometry = geometry, array = array)
	defaults <- builtin_defaults()
	key_scaling <- builtin_key_scaling()
	for (kind in names(fns)) {
		for (name in names(fns[[kind]])) {
			entry <- pattern_entry(
				name,
				"gridpattern",
				kind,
				fns[[kind]][[name]],
				"builtin",
				validate_defaults(defaults[[name]] %||% list()),
				validate_key_scaling(key_scaling[[name]] %||% DEFAULT_KEY_SCALING)
			)
			assign(pattern_key("gridpattern", name), entry, envir = pattern_registry)
		}
	}
	invisible(NULL)
}

# builtin patterns whose `key_scaling` isn't `DEFAULT_KEY_SCALING`
builtin_key_scaling <- function() {
	list(
		# NB. "rose" (angular) and "ambient" (noise) `pattern_frequency` aren't inverse lengths
		wave = c(DEFAULT_KEY_SCALING, pattern_amplitude = 1, pattern_frequency = -1)
	)
}

# builtin pattern-specific defaults (replacing `GENERIC_DEFAULTS`)
builtin_defaults <- function() {
	list(
		ambient = list(
			pattern_type = "simplex",
			pattern_frequency = 0.01,
			pattern_interpolator = "quintic", # perlin, simplex, value
			pattern_fractal = function(params, gp) {
				switch(params$pattern_type, worley = "none", "fbm")
			},
			pattern_octaves = 3, # all but white
			pattern_lacunarity = 2, # all but white
			pattern_gain = 0.5, # all but white
			pattern_pertubation = "none", # all
			pattern_pertubation_amplitude = 1, # all
			pattern_value = "cell", # worley
			pattern_distance_ind = c(1, 2), # worley
			pattern_jitter = 0.45 # worley
		),
		aRtsy = list(pattern_type = "strokes"),
		crosshatch = list(pattern_fill2 = function(params, gp) params$pattern_fill),
		hatch = list(pattern_type = "gules", pattern_subtype = "combinatorial"),
		image = list(
			pattern_type = "fit",
			pattern_gravity = function(params, gp) {
				switch(params$pattern_type, tile = "southwest", "center")
			}
		),
		magick = list(
			pattern_type = "hexagons",
			pattern_filter = "box"
		),
		placeholder = list(pattern_type = "bear"),
		polygon_tiling = list(pattern_type = "square"),
		regular_polygon = list(pattern_shape = "convex6", pattern_scale = 0.5),
		text = list(
			pattern_shape = "X",
			pattern_size = function(params, gp) gp$fontsize %||% 12
		),
		wave = list(
			pattern_type = "indented",
			pattern_amplitude = function(params, gp) 0.5 * params$pattern_spacing,
			pattern_frequency = function(params, gp) 1 / params$pattern_spacing
		),
		weave = list(
			pattern_type = "plain",
			pattern_fill2 = function(params, gp) params$pattern_fill
		)
	)
}

# registry entries (optionally only those named `name`) whose owner is the user or a loaded package
registry_entries <- function(name = NULL) {
	# `ls()`'s (locale-aware) sort dominates the cost of large registries
	# so only sort the keys that match (keeping the order deterministic)
	keys <- ls(pattern_registry, all.names = TRUE, sorted = FALSE)
	if (!is.null(name)) {
		keys <- keys[endsWith(keys, paste0("::", name))]
	}
	entries <- mget(sort(keys), envir = pattern_registry)
	entries <- Filter(function(e) e$owner == USER_OWNER || isNamespaceLoaded(e$owner), entries)
	unname(entries)
}

# (legacy) patterns set by the user via `options()`
option_entries <- function(name = NULL) {
	geometry <- getOption("ggpattern_geometry_funcs")
	array <- getOption("ggpattern_array_funcs")
	if (!is.null(name)) {
		geometry <- geometry[names(geometry) == name]
		array <- array[names(array) == name]
	}
	entries <- c(
		lapply(names(geometry), function(n) {
			pattern_entry(n, USER_OWNER, "geometry", geometry[[n]], "options")
		}),
		lapply(names(array), function(n) {
			pattern_entry(n, USER_OWNER, "array", array[[n]], "options")
		})
	)
	entries
}

# all of the user's patterns named `name` (from `register_pattern()` and/or `options()`)
user_entries <- function(name) {
	entries <- c(list(pattern_registry[[pattern_key(USER_OWNER, name)]]), option_entries(name))
	Filter(Negate(is.null), entries)
}

# the user's pattern named `name` (or `NULL`)
# errors if the user has more than one (from `register_pattern()` and/or `options()`)
# since they share the same qualified name so can't be chosen between
user_entry <- function(name) {
	entries <- user_entries(name)
	if (length(entries) > 1L) {
		abort_user_conflict(name, entries)
	}
	if (length(entries)) entries[[1L]]
}

abort_user_conflict <- function(name, entries) {
	abort(
		user_conflict_message(name, entries),
		class = "gridpattern_ambiguous_pattern",
		pattern = name,
		call = NULL
	)
}

user_conflict_message <- function(name, entries) {
	sources <- vapply(
		entries,
		function(e) {
			if (e$source == "register_pattern") {
				glue(
					'Registered by `register_pattern()` (remove with `unregister_pattern("{name}")`)'
				)
			} else {
				glue('Set by `options("ggpattern_{e$kind}_funcs")`')
			}
		},
		character(1L)
	)
	c(
		glue('There are multiple patterns named "{name}" owned by "{USER_OWNER}".'),
		rlang::set_names(sources, rep_len("*", length(sources))),
		i = "Remove all but one of them (`prefer_pattern()` can't choose between them)."
	)
}

# candidate entries for bare pattern name `name` with (at most) one entry per owner
pattern_candidates <- function(name) {
	entries <- Filter(function(e) e$owner != USER_OWNER, registry_entries(name))
	user <- user_entry(name)
	if (!is.null(user)) {
		entries <- c(entries, list(user))
	}
	entries
}

# returns registry entry for pattern `pattern`
# if `load` a qualified name (or a bare name preferred to a package) loads that package's namespace
resolve_pattern <- function(pattern, load = TRUE) {
	if (!rlang::is_string(pattern) || !nzchar(pattern)) {
		abort("`pattern` must be a non-empty string.")
	}
	if (grepl("::", pattern, fixed = TRUE)) {
		return(resolve_qualified_pattern(pattern, load = load))
	}
	preferred <- pattern_preferences[[pattern]]
	if (!is.null(preferred)) {
		key <- pattern_key(preferred, pattern)
		return(
			lookup_qualified_pattern(key, load = load) %||% abort_missing_preference(pattern, key)
		)
	}
	candidates <- pattern_candidates(pattern)
	if (length(candidates) == 1L) {
		return(candidates[[1L]])
	}
	if (length(candidates) == 0L) {
		abort_unknown_pattern(pattern)
	}
	abort_pattern_conflict(pattern, vapply(candidates, `[[`, character(1L), "owner"))
}

abort_pattern_conflict <- function(name, owners) {
	owners <- sort(owners)
	keys <- pattern_key(owners, name)
	qualified <- paste0('"', keys, '"')
	prefer <- paste0('`prefer_pattern("', keys, '")`')
	bullets <- rep_len("*", length(owners))
	abort(
		c(
			glue('Pattern "{name}" registered by {length(owners)} owners.'),
			" " = "Either pick the one you want with `::`:",
			rlang::set_names(qualified, bullets),
			" " = "Or declare a preference with `prefer_pattern()`:",
			rlang::set_names(prefer, bullets)
		),
		class = "gridpattern_ambiguous_pattern",
		pattern = name,
		call = NULL
	)
}

abort_unknown_pattern <- function(pattern) {
	abort(
		c(
			glue('Unknown pattern "{pattern}".'),
			i = "See `registered_patterns()` for available patterns."
		),
		class = "gridpattern_unknown_pattern",
		pattern = pattern,
		call = NULL
	)
}

abort_missing_preference <- function(name, key) {
	abort(
		c(
			glue('Preferred pattern "{key}" for "{name}" isn\'t registered.'),
			i = glue('Use `unprefer_pattern("{key}")` to remove this preference.')
		),
		class = "gridpattern_unknown_pattern",
		pattern = key,
		call = NULL
	)
}

resolve_qualified_pattern <- function(pattern, load = TRUE) {
	lookup_qualified_pattern(pattern, load = load) %||% abort_unknown_pattern(pattern)
}

# returns registry entry for qualified pattern `pattern` or `NULL`
# if `load` loads the owner's namespace (if installed) so it may register its patterns
lookup_qualified_pattern <- function(pattern, load = TRUE) {
	owner <- owner_name(pattern)
	if (owner == USER_OWNER) {
		return(user_entry(bare_name(pattern)))
	}
	if (!isNamespaceLoaded(owner)) {
		if (!load) {
			return(NULL)
		}
		# ignore any stale entry left by a since unloaded (and now unloadable) package
		if (!requireNamespace(owner, quietly = TRUE)) {
			return(NULL)
		}
	}
	pattern_registry[[pattern]]
}

get_pattern_fn <- function(entry) {
	if (entry$kind == "array") {
		function(...) create_pattern_array(..., array_fn = entry$fn)
	} else {
		entry$fn
	}
}
