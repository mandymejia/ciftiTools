#' Platform detection and per-platform overrides
#' @keywords internal
#' @name platform
NULL

# ----------------------------------------------------------------------------
# Predicates
# ----------------------------------------------------------------------------

#' Is the host running macOS Tahoe (26.0+)?
#' @keywords internal
is_tahoe <- function() {
  if (unname(Sys.info()["sysname"]) != "Darwin") return(FALSE)
  v <- tryCatch(
    as.numeric_version(system("sw_vers -productVersion", intern = TRUE)),
    error = function(e) NA, warning = function(w) NA
  )
  isTRUE(!is.na(v) && v >= as.numeric_version("26.0"))
}

#' Is the rgl web backend in use?
#' Single source of truth for branching on web vs native render path.
#' @noRd
web_render_active <- function() {
  isTRUE(getOption("ciftiTools.web_render"))
}

# ----------------------------------------------------------------------------
# Actions
# ----------------------------------------------------------------------------

#' Switch ciftiTools onto the rgl web render backend.
#' Sets both options atomically — `rgl.useNULL` (no native display) is
#' required for the web path, so it's enforced here rather than left to
#' callers to remember.
#' @noRd
enable_web_render <- function() {
  options(rgl.useNULL = TRUE, ciftiTools.web_render = TRUE)
}

#' Let headless Chrome render WebGL for rgl snapshots.
#'
#' Since Chrome 137, Chrome no longer falls back to its SwiftShader software
#' renderer for WebGL unless `--enable-unsafe-swiftshader` is given. Headless
#' Chrome has no GPU, so without the flag the rgl widget has no WebGL context,
#' its page never finishes loading, `webshot2::webshot()` times out, and
#' `rgl::snapshot3d()` falls back to `rgl.snapshot()`, which writes a blank
#' (black) PNG on the null device.
#'
#' The flag is added to chromote's Chrome arguments. Chrome arguments only
#' apply when Chrome is launched, so a running default chromote browser
#' started without the flag is closed; `webshot2` then launches a new one.
#' @noRd
enable_chrome_webgl <- function() {
  flag <- "--enable-unsafe-swiftshader"
  chrome_args <- chromote::get_chrome_args()
  if (flag %in% chrome_args) return(invisible(FALSE))
  chromote::set_chrome_args(c(chrome_args, flag))
  restart_default_chromote()
  invisible(TRUE)
}

#' Close chromote's default browser, so that new Chrome settings (arguments,
#' or which Chrome to use) take effect: `webshot2` launches a new one.
#' @noRd
restart_default_chromote <- function() {
  if (chromote::has_default_chromote_object()) {
    try(chromote::default_chromote_object()$close(), silent = TRUE)
  }
  invisible(NULL)
}

#' The R command that downloads headless Chrome into chromote's cache, where
#' ciftiTools finds it in every later session.
#' @noRd
chrome_download_cmd <- function() {
  "chromote::chrome_versions_add(\"latest-stable\", \"chrome-headless-shell\")"
}

#' The newest chrome-headless-shell already downloaded into chromote's cache.
#'
#' Never downloads anything. chromote's list of installed versions is only
#' read once something has been downloaded, because reading it otherwise
#' downloads Google's list of Chrome versions.
#' @return Its path, or `NULL` if none is downloaded.
#' @noRd
cached_headless_chrome <- function() {
  cache <- tryCatch(chromote::chrome_versions_path_cache(), error = function(e) "")
  if (!length(dir(cache))) return(NULL)
  versions <- tryCatch(
    suppressMessages(chromote::chrome_versions_list(
      "installed", binary = "chrome-headless-shell"
    )),
    error = function(e) NULL
  )
  if (is.null(versions) || !nrow(versions)) return(NULL)
  versions$path[1] # Sorted newest first.
}

#' Find the Chrome to save PNGs with on the web render backend.
#'
#' Unless the user already chose a Chrome with `CHROMOTE_CHROME` (which
#' `chromote::local_chrome_version()` also sets), a downloaded
#' chrome-headless-shell is selected for the rest of the session. It is
#' preferred over the system Chrome, which is flaky for repeated captures.
#' @return A list: `path`, the Chrome to use (`NULL` if none); `headless`,
#'  whether it is chrome-headless-shell; and `want_headless`, whether to offer
#'  to download chrome-headless-shell (no Chrome, or a system Chrome the user
#'  did not choose).
#' @noRd
find_render_chrome <- function() {
  if (!requireNamespace("chromote", quietly = TRUE)) {
    return(list(path = NULL, headless = FALSE, want_headless = TRUE))
  }
  user_chose <- nzchar(Sys.getenv("CHROMOTE_CHROME"))
  if (!user_chose) {
    headless <- cached_headless_chrome()
    if (!is.null(headless)) {
      Sys.setenv(CHROMOTE_CHROME = headless)
      restart_default_chromote()
    }
  }
  path <- tryCatch(
    suppressMessages(chromote::find_chrome()),
    error = function(e) NULL
  )
  if (is.null(path) || !nzchar(path)) path <- NULL
  headless <- !is.null(path) && grepl("chrome-headless-shell", path, fixed = TRUE)
  list(
    path = path, headless = headless,
    want_headless = is.null(path) || (!headless && !user_chose)
  )
}

# Remembers, for the session, that the user declined `offer_render_setup()`.
.render_setup <- new.env(parent = emptyenv())

#' Offer to install what the render backend is missing.
#'
#' Asks at most once per session, and only in an interactive session: when
#' knitting or running a script, `check_render_backend()` stops with
#' instructions instead.
#' @param missing_pkgs R packages to install.
#' @param get_chrome Download chrome-headless-shell?
#' @return Whether the user agreed (and so anything may have changed).
#' @noRd
offer_render_setup <- function(missing_pkgs, get_chrome) {
  if (!interactive() || isTRUE(.render_setup$declined)) return(FALSE)
  if (!length(missing_pkgs) && !get_chrome) return(FALSE)
  steps <- c(
    if (length(missing_pkgs)) {
      paste0("install the R package(s) ", paste(missing_pkgs, collapse = ", "))
    },
    if (get_chrome) {
      "download headless Chrome (about 220 MB, saved in chromote's cache)"
    }
  )
  ok <- isTRUE(utils::askYesNo(paste0(
    "On this system, ciftiTools draws brain surfaces with a web browser. ",
    "To do that it needs to ", paste(steps, collapse = " and "),
    ". This is only needed once. Do it now?"
  )))
  if (!ok) {
    .render_setup$declined <- TRUE
    return(FALSE)
  }
  if (length(missing_pkgs)) utils::install.packages(missing_pkgs)
  if (get_chrome && requireNamespace("chromote", quietly = TRUE)) {
    try(chromote::chrome_versions_add("latest-stable", "chrome-headless-shell"))
  }
  TRUE
}

#' Take a PNG snapshot of the current rgl scene on the web render backend.
#'
#' `rgl::snapshot3d()` only warns when `webshot2::webshot()` fails, then
#' writes a blank PNG with `rgl.snapshot()`. Stop instead, so a failure is
#' never saved as a black image.
#' @param fname The PNG file to write.
#' @noRd
web_snapshot <- function(fname) {
  # Seconds for Chrome to draw the scene before the screenshot. Not a
  # documented option: the tests lower it, to save time (see "tests/testthat/setup.R").
  delay <- getOption("ciftiTools_snapshot_delay", 0.5)
  withCallingHandlers(
    suppressMessages(rgl::snapshot3d(fname, delay = delay)),
    warning = function(w) {
      if (grepl("webshot", conditionMessage(w), fixed = TRUE)) {
        stop(
          "Could not save the PNG: `webshot2::webshot()` failed to capture ",
          "the rgl scene with headless Chrome (", conditionMessage(w), ").",
          call. = FALSE
        )
      }
    }
  )
}

#' Startup notice when the web render backend is active.
#' Returns "" when web render isn't active, so callers can always paste it.
#' Body lines nest inside the welcome banner's bottom section in the same
#' style as `wb_path_request()` — `*****` borders are owned by `welcome_msg()`.
#' @noRd
web_render_notice <- function() {
  if (!web_render_active()) return("")
  paste(
    "\n                                                                 ",
    "     macOS 26+: brain surfaces are drawn with a web browser.     ",
    "     The first time a PNG is saved, ciftiTools offers to set     ",
    "     this up. rgl warnings about OpenGL can be disregarded.      ",
    sep = '\n'
  )
}

# ----------------------------------------------------------------------------
# Registry of per-platform overrides
# ----------------------------------------------------------------------------

# Entry fields:
#   name   : unique label
#   when   : nullary predicate; entry fires iff TRUE
#   apply  : nullary thunk to run when `when()` is TRUE
#   reason : free-form rationale
#
# Web-backend entries use `enable_web_render` so the useNULL + web_render
# pair stays in lockstep.
.platform_overrides <- list(
  list(
    name   = "macOS Tahoe -> rgl web backend",
    when   = is_tahoe,
    apply  = enable_web_render,
    reason = "Apple's OpenGL/XQuartz path is broken on macOS Tahoe (26.0+)."
  )
)

#' Run every override whose `when` matches the host
#'
#' Errors inside `apply` become warnings so a bad override can't block attach.
#' @keywords internal
apply_platform_overrides <- function() {
  fired <- character()
  for (ov in .platform_overrides) {
    matches <- isTRUE(tryCatch(ov$when(), error = function(e) FALSE))
    if (!matches) next
    tryCatch(
      ov$apply(),
      error = function(e) warning(
        "Platform override '", ov$name, "' failed: ", conditionMessage(e),
        call. = FALSE
      )
    )
    fired <- c(fired, ov$name)
  }
  invisible(fired)
}

# ----------------------------------------------------------------------------
# View-function dependency check
# ----------------------------------------------------------------------------

#' Verify the rgl rendering backend has what it needs.
#' Required deps depend on the path that will run:
#'   native               -> rgl
#'   HTML widget fallback -> rgl + htmlwidgets
#'   web PNG (Tahoe etc)  -> rgl + webshot2 + htmlwidgets + Chrome
#' @param fname As passed to the view function.
#' @keywords internal
check_render_backend <- function(fname = FALSE) {
  # Power user opting in via options() should still get the useNULL pair.
  if (web_render_active() && !isTRUE(getOption("rgl.useNULL"))) {
    enable_web_render()
  }
  on_useNULL <- isTRUE(getOption("rgl.useNULL"))
  on_web     <- web_render_active()
  # Any file name which is not an HTML file will be saved as a PNG.
  wants_png  <- isTRUE(fname) ||
    (is.character(fname) && !any(grepl("\\.html$", fname)))

  will_use_web_png   <- on_useNULL && on_web && wants_png
  will_render_widget <- on_useNULL && !will_use_web_png

  needed <- "rgl"
  if (will_render_widget) needed <- c(needed, "htmlwidgets")
  if (will_use_web_png)   needed <- c(needed, "webshot2", "htmlwidgets")
  find_missing_pkgs <- function() {
    unique(needed[!vapply(needed, requireNamespace, FALSE, quietly = TRUE)])
  }
  missing_pkgs <- find_missing_pkgs()

  # For web PNGs, find Chrome, selecting a downloaded chrome-headless-shell.
  chrome <- if (will_use_web_png) { find_render_chrome() } else { NULL }

  # In an interactive session, offer once to set up anything missing.
  get_chrome <- isTRUE(chrome$want_headless)
  if (offer_render_setup(missing_pkgs, get_chrome)) {
    missing_pkgs <- find_missing_pkgs()
    if (will_use_web_png) chrome <- find_render_chrome()
  }

  problems <- character()
  if (length(missing_pkgs)) {
    problems <- c(problems, sprintf(
      "Missing R package(s): %s. Install with `install.packages(c(%s))`.",
      paste(missing_pkgs, collapse = ", "),
      paste(sprintf("'%s'", missing_pkgs), collapse = ", ")
    ))
  }

  # Chrome state for web PNG: silent (chrome-headless-shell), warn (regular
  # Chrome — flaky), or error (no Chrome at all).
  if (will_use_web_png && !"webshot2" %in% missing_pkgs) {
    if (is.null(chrome$path)) {
      problems <- c(problems, paste0(
        "No Chrome to save PNG files with. Download headless Chrome once ",
        "with `", chrome_download_cmd(), "`; ciftiTools will then find it ",
        "automatically in every session."
      ))
    } else if (!chrome$headless) {
      warning(
        "Using regular Chrome for PNG generation; this is known to flake ",
        "under repeated calls (e.g. knitting). For reliable output, use ",
        "headless Chrome: download it once with `", chrome_download_cmd(), "`.",
        call. = FALSE
      )
    }
  }
  # Any headless-Chrome capture of an rgl scene needs WebGL: our PNGs, and also
  #   knitr's screenshots of widgets when knitting to a non-HTML format.
  if (on_web && requireNamespace("chromote", quietly = TRUE)) {
    enable_chrome_webgl()
  }
  if (length(problems)) {
    stop("`view_xifti_surface` cannot render:\n  - ",
         paste(problems, collapse = "\n  - "),
         call. = FALSE)
  }
  invisible(NULL)
}
