# Tests for R/ReportingHelpers.R. Plain ggplots, no Monolix project needed,
# except for the panel builders (section "panel builders", test project PK_run01).

.legendPlot <- function(data = mtcars) {
	ggplot2::ggplot(data, ggplot2::aes(wt, mpg, colour = factor(cyl))) + ggplot2::geom_point()
}
.plainPlot <- function() ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()

# panels of a page (patchwork stores all but the last panel in $patches$plots)
.pagePanels <- function(page) c(page$patches$plots, list(page))

################################################################################
# theme, palette, labels

test_that("reportTheme sets the most specific axis elements", {
	th <- .reportTheme(font = "sans", base = 10)
	expect_s3_class(th, "theme")
	expect_equal(th$axis.line.x.bottom$linewidth, 0.3)
	expect_equal(th$axis.line.y.left$linewidth, 0.3)
	expect_equal(th$text$size, 10)
	expect_equal(th$axis.text$size, 9)
	expect_equal(th$plot.title$size, 11)
	expect_equal(th$text$family, "sans")
})

test_that("tflPalette returns n colours and recycles with a warning", {
	expect_length(.tflPalette(), 12)
	expect_equal(.tflPalette(2), c("#4477AA", "#EE6677"))
	expect_length(.tflPalette(0), 0)
	expect_warning(p <- .tflPalette(14), "recycled")
	expect_equal(p[13:14], .tflPalette(2))
	expect_error(.tflPalette("a"), "non-negative")
})

test_that(".withUnit adds the unit only when there is one", {
	expect_equal(.withUnit("Time", "h"), "Time (h)")
	expect_equal(.withUnit("Time", NULL), "Time")
	expect_equal(.withUnit("Time", NA), "Time")
	expect_equal(.withUnit("Time", ""), "Time")
})

test_that(".tflPlotDefaults matches the connector style", {
	d <- .tflPlotDefaults()
	expect_equal(d$point$color, "#4682B4")
	expect_equal(d$censored$color, "#D44242")
	expect_equal(d$point$size, 1)
	expect_equal(d$empPercentile$linewidth, 0.5)
})

################################################################################
# source caption

test_that("sourceCaption builds the project and script lines", {
	expect_equal(.sourceCaption("a/run.mlxtran", "b/report.qmd"),
							 "Project source: a/run.mlxtran\nScript source: b/report.qmd")
	expect_equal(.sourceCaption("p", ""), "Project source: p")
	expect_equal(.sourceCaption(NA_character_, "s"), "Script source: s")
	expect_null(.sourceCaption("", ""))
})

################################################################################
# panel builders

test_that(".panelArgs merges defaults < user < fixed", {
	expect_equal(.panelArgs(list(grid = FALSE, legend = TRUE), list(grid = TRUE), list(ylog = TRUE)),
							 list(grid = TRUE, legend = TRUE, ylog = TRUE))
	# the user cannot override a fixed value
	expect_equal(.panelArgs(list(), list(ylog = FALSE), list(ylog = TRUE)), list(ylog = TRUE))
	# nested lists are merged, NULL user list = no change
	expect_equal(.panelArgs(user = list(individualSelection = list(ids = "1", x = 1)),
													fixed = list(individualSelection = list(ids = "2"))),
							 list(individualSelection = list(ids = "2", x = 1)))
	expect_equal(.panelArgs(list(a = 1), NULL), list(a = 1))
	expect_equal(.panelArgs(), list())
})

# the tests below need the test project.
# lixoftConnectors plots write chart data into the project's results folder,
# so the builders are tested on a temporary copy: the repository stays clean.
.localProjectCopy <- function(env = parent.frame()) {
	src <- "test-projects/monolix"
	dir <- withr::local_tempdir(.local_envir = env)
	file.copy(file.path(src, c("PK_run01.mlxtran", "data_totDrug.csv")), dir)
	file.copy(file.path(src, "PK_run01"), dir, recursive = TRUE)
	file.path(dir, "PK_run01.mlxtran")
}

.yTrans <- function(p) {
	b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))
	b$layout$panel_scales_y[[1]]$trans$name
}

test_that(".plotIndividualFitPanels returns one panel per subject and scale", {
	withr::local_options(TFLMonolixSuite.verbose = FALSE)
	.ensureProjectLoaded(.localProjectCopy())
	ids <- as.character(lixoftConnectors::getEstimatedIndividualParameters()[[1]]$id)[1:2]

	panels <- suppressWarnings(.plotIndividualFitPanels(ids, timeUnit = "h", concUnit = "mg/L"))
	expect_length(panels, 4)
	expect_true(all(vapply(panels, inherits, logical(1), what = "ggplot")))
	# order: subject 1 lin, subject 1 log, subject 2 lin, subject 2 log
	expect_equal(vapply(panels, .yTrans, character(1)),
							 c("identity", "log-10", "identity", "log-10"))
	# axis titles with units; analyte defaults to the observation name
	expect_equal(panels[[1]]$labels$x, "Time (h)")
	expect_equal(panels[[1]]$labels$y, "DV (mg/L)")
})

test_that(".plotIndividualFitPanels merges settings and checks ids", {
	withr::local_options(TFLMonolixSuite.verbose = FALSE)
	.ensureProjectLoaded(.localProjectCopy())
	id <- as.character(lixoftConnectors::getEstimatedIndividualParameters()[[1]]$id)[1]

	one <- suppressWarnings(.plotIndividualFitPanels(id, analyte = "Drug", scales = "semilog"))
	expect_length(one, 1)
	expect_equal(.yTrans(one[[1]]), "log-10")
	expect_equal(one[[1]]$labels$y, "Drug")                          # no unit given

	# user settings override the builder defaults
	own <- suppressWarnings(.plotIndividualFitPanels(id, scales = "linear",
																									 settings = list(ylab = "My label")))
	expect_equal(own[[1]]$labels$y, "My label")
	# ylog is set by `scales`, not by the user
	fixed <- suppressWarnings(.plotIndividualFitPanels(id, scales = "linear",
																										 settings = list(ylog = TRUE)))
	expect_equal(.yTrans(fixed[[1]]), "identity")

	expect_error(.plotIndividualFitPanels(c(id, "nope")), "Unknown subject id\\(s\\): nope")
})

test_that(".randomEffectParameters lists the parameters with a random effect", {
	withr::local_options(TFLMonolixSuite.verbose = FALSE)
	.ensureProjectLoaded(.localProjectCopy())
	expect_equal(.randomEffectParameters(), c("Tlag", "ka", "V", "Cl"))
})

test_that(".plotRandomEffectsCorrelationPanels returns one panel per pair", {
	withr::local_options(TFLMonolixSuite.verbose = FALSE)
	.ensureProjectLoaded(.localProjectCopy())
	axes <- function(p) c(x = deparse(p$labels$x), y = deparse(p$labels$y))

	# 4 parameters -> 6 pairs, lower triangle: (ka, Tlag), (V, Tlag), (V, ka), ...
	all <- suppressWarnings(.plotRandomEffectsCorrelationPanels())
	expect_length(all, 6)
	expect_true(all(vapply(all, inherits, logical(1), what = "ggplot")))
	expect_equal(axes(all[[1]]), c(x = "expression(eta[Tlag])", y = "expression(eta[ka])"))
	expect_equal(axes(all[[3]]), c(x = "expression(eta[ka])",   y = "expression(eta[V])"))

	# selected parameters, in the given order; upper triangle swaps the axes
	sel <- suppressWarnings(.plotRandomEffectsCorrelationPanels(c("V", "Cl", "ka")))
	expect_length(sel, 3)
	expect_equal(axes(sel[[1]]), c(x = "expression(eta[V])", y = "expression(eta[Cl])"))
	up <- suppressWarnings(.plotRandomEffectsCorrelationPanels(c("V", "Cl"), triangle = "upper"))
	expect_equal(axes(up[[1]]), c(x = "expression(eta[Cl])", y = "expression(eta[V])"))

	expect_error(.plotRandomEffectsCorrelationPanels(c("V", "nope")), "No random effect for parameter\\(s\\): nope")
	expect_error(.plotRandomEffectsCorrelationPanels("V"), "At least 2 parameters")
})

test_that(".plotGOFPanels returns the 8 panels with unit axis titles", {
	withr::local_options(TFLMonolixSuite.verbose = FALSE)
	.ensureProjectLoaded(.localProjectCopy())

	gof <- suppressWarnings(suppressMessages(.plotGOFPanels(timeUnit = "h", concUnit = "mg/L")))
	expect_length(gof, 8)
	expect_true(all(vapply(gof, inherits, logical(1), what = "ggplot")))
	xlabs <- vapply(gof, function(p) as.character(p$labels$x), character(1))
	expect_equal(xlabs, c("Individual predictions (mg/L)", "log(Individual predictions) (mg/L)",
												"Time (h)", "Population predictions (mg/L)",
												"Time (h)", "Individual predictions (mg/L)",
												"Time (h)", "Individual predictions (mg/L)"))
	expect_equal(gof[[1]]$labels$y, "Observations (mg/L)")
	expect_equal(.yTrans(gof[[1]]), "identity")
	expect_equal(.yTrans(gof[[2]]), "log-10")                          # log-log panel
})

test_that(".plotGOFPanels selects panels and passes bins to both packages", {
	withr::local_options(TFLMonolixSuite.verbose = FALSE)
	.ensureProjectLoaded(.localProjectCopy())
	gofPanels <- function(...) suppressWarnings(suppressMessages(.plotGOFPanels(...)))

	# selection, in the given order
	sel <- gofPanels(panels = c("iwresTime", "obsVsPred"))
	expect_length(sel, 2)
	expect_equal(sel[[1]]$labels$x, "Time")                           # no unit given
	expect_equal(sel[[2]]$labels$x, "Individual predictions")

	# nbBins reaches the monolixSuiteTFL |IWRES| plot (its own default is 5 bins)
	empPoints <- function(p) {
		b  <- suppressWarnings(ggplot2::ggplot_build(p))
		ln <- b$data[vapply(b$data, function(d) "linetype" %in% names(d) && "group" %in% names(d), logical(1))]
		length(unique(round(ln[[1]]$x, 6)))
	}
	expect_gt(empPoints(gofPanels(panels = "absIwresTime", nbBins = 10)[[1]]),
						empPoints(gofPanels(panels = "absIwresTime", nbBins = 4)[[1]]))

	# one settings list per plot type
	expect_error(.plotGOFPanels(settings = list(grid = TRUE)), "one list per plot type")
	expect_error(.plotGOFPanels(panels = "nope"))
})

test_that(".plotRandomEffectsVsCovariatePanels returns one panel per parameter and covariate", {
	withr::local_options(TFLMonolixSuite.verbose = FALSE)
	.ensureProjectLoaded(.localProjectCopy())
	covPanels <- function(...) suppressWarnings(suppressMessages(.plotRandomEffectsVsCovariatePanels(...)))
	xlab <- function(p) as.character(p$labels$x)
	ylab <- function(p) deparse(p$labels$y)

	# PK_run01: 4 random effects; covariates AGE, HEIGHT, WEIGHT (continuous), DOSE, SEX (categorical)
	all <- covPanels()
	expect_length(all, 4 * 5)
	expect_true(all(vapply(all, inherits, logical(1), what = "ggplot")))

	# type filter; order: for each parameter, all covariates
	cont <- covPanels(parameters = c("V", "Cl"), type = "continuous")
	expect_equal(vapply(cont, xlab, character(1)), rep(c("AGE", "HEIGHT", "WEIGHT"), 2))
	expect_equal(vapply(cont, ylab, character(1)),
							 rep(c("expression(eta[V])", "expression(eta[Cl])"), each = 3))
	expect_length(covPanels(type = "categorical"), 4 * 2)

	# explicit covariates, in the given order, with units where given
	sel <- covPanels(parameters = "V", covariates = c("WEIGHT", "SEX"), covariateUnits = c(WEIGHT = "kg"))
	expect_equal(vapply(sel, xlab, character(1)), c("WEIGHT (kg)", "SEX"))

	expect_error(.plotRandomEffectsVsCovariatePanels(parameters = "nope"), "No random effect")
	expect_error(.plotRandomEffectsVsCovariatePanels(covariates = "nope"), "Unknown covariate\\(s\\): nope")
})

################################################################################
# page assembly internals

test_that(".legendSize counts drawn legend entries", {
	expect_equal(.legendSize(.legendPlot()), 3)                        # 3 cylinder groups
	expect_equal(.legendSize(.legendPlot(mtcars[mtcars$cyl != 8, ])), 2)
	expect_equal(.legendSize(.plainPlot()), 0)
	expect_equal(.legendSize(.noLegend(.legendPlot())), 0)            # guides() off
	expect_equal(.legendSize(.legendPlot() + ggplot2::theme(legend.position = "none")), 0)
	expect_equal(.legendSize("not a plot"), 0)
})

test_that(".colHeader sets a centred title and .padPage fills with spacers", {
	p <- .colHeader(.plainPlot(), "Linear scale")
	expect_equal(p$labels$title, "Linear scale")
	expect_equal(p$theme$plot.title$hjust, 0.5)

	pp <- .padPage(list(.plainPlot()), 3)
	expect_length(pp, 3)
	expect_s3_class(pp[[3]], "spacer")
	expect_length(.padPage(list(.plainPlot(), .plainPlot()), 2), 2)
})

################################################################################
# assemblePages

test_that("assemblePages splits panels into pages and pads only multi-page figures", {
	panels <- rep(list(.plainPlot()), 5)
	pages  <- .assemblePages(panels, ncol = 2, nrow = 2, footnote = FALSE)
	expect_length(pages, 2)
	expect_s3_class(pages[[1]], "patchwork")
	expect_length(.pagePanels(pages[[1]]), 4)
	last <- .pagePanels(pages[[2]])
	expect_length(last, 4)                                            # padded to 2 x 2
	expect_equal(sum(vapply(last, inherits, logical(1), what = "spacer")), 3)

	# a single page is not padded
	one <- .assemblePages(rep(list(.plainPlot()), 3), ncol = 2, nrow = 2, footnote = FALSE)
	expect_length(one, 1)
	expect_length(.pagePanels(one[[1]]), 3)
})

test_that("assemblePages accepts a single ggplot", {
	pages <- .assemblePages(.legendPlot(), ncol = 1, nrow = 1, footnote = FALSE)
	expect_length(pages, 1)
	expect_length(.pagePanels(pages[[1]]), 1)
})

test_that("assemblePages keeps one legend per page", {
	small  <- .legendPlot(mtcars[mtcars$cyl != 8, ])                 # 2 entries
	full   <- .legendPlot()                                          # 3 entries
	panels <- list(small, full, .plainPlot(), small)

	nLegends <- function(page) sum(vapply(.pagePanels(page), .legendSize, numeric(1)) > 0)
	auto <- .assemblePages(panels, ncol = 2, nrow = 2, footnote = FALSE)[[1]]
	expect_equal(nLegends(auto), 1)
	expect_equal(.legendSize(.pagePanels(auto)[[2]]), 3)              # "auto" -> most entries

	first <- .assemblePages(panels, ncol = 2, nrow = 2, legendFrom = 1, footnote = FALSE)[[1]]
	expect_equal(.legendSize(.pagePanels(first)[[1]]), 2)
	expect_equal(nLegends(first), 1)

	none <- .assemblePages(panels, ncol = 2, nrow = 2, legendFrom = NULL, footnote = FALSE)[[1]]
	expect_equal(nLegends(none), 0)
})

test_that("assemblePages puts column headers on the first row of every page", {
	panels <- rep(list(.plainPlot()), 6)
	pages  <- .assemblePages(panels, ncol = 2, nrow = 2,
													colHeaders = c("Linear scale", "Semi-log scale"), footnote = FALSE)
	for (page in pages) {
		titles <- vapply(.pagePanels(page), function(p) p$labels$title %||% NA_character_, character(1))
		expect_equal(titles[1:2], c("Linear scale", "Semi-log scale"))
		expect_true(all(is.na(titles[-(1:2)])))
	}
})

test_that("assemblePages adds the footnote and the title", {
	page <- .assemblePages(.plainPlot(), 1, 1, footnote = "Project source: x", title = "T")[[1]]
	expect_equal(page$patches$annotation$caption, "Project source: x")
	expect_equal(page$patches$annotation$title, "T")

	noFoot <- .assemblePages(.plainPlot(), 1, 1, footnote = FALSE)[[1]]
	expect_null(noFoot$patches$annotation$caption)
})

test_that("assemblePages validates its arguments", {
	expect_error(.assemblePages(list()), "non-empty list of ggplots")
	expect_error(.assemblePages(list(.plainPlot(), "x")), "non-empty list of ggplots")
	expect_error(.assemblePages(.plainPlot(), ncol = 0), "`ncol`")
	expect_error(.assemblePages(.plainPlot(), legendFrom = "first"), "legendFrom")
})

################################################################################
# report glue

test_that("printPages writes a page break between pages only", {
	withr::local_pdf(NULL)
	# "sans": the null pdf device has no Arial
	pages <- .assemblePages(rep(list(.plainPlot()), 3), ncol = 1, nrow = 1, footnote = FALSE,
												 theme = .reportTheme(font = "sans"))
	out <- capture.output(res <- .printPages(pages))
	expect_equal(sum(grepl("{{< pagebreak >}}", out, fixed = TRUE)), 2)
	expect_identical(res, pages)

	out1 <- capture.output(.printPages(pages[1], pageBreak = "BREAK"))
	expect_false(any(grepl("BREAK", out1)))
})

test_that("getDocxTextArea returns the text area of a docx", {
	skip_if_not_installed("officer")
	f <- withr::local_tempfile(fileext = ".docx")
	print(officer::read_docx(), target = f)
	d <- officer::docx_dim(officer::read_docx(f))
	area <- .getDocxTextArea(f)
	expect_named(area, c("width", "height"))
	expect_equal(area[["width"]], unname(d$page["width"] - d$margins["left"] - d$margins["right"]))
	expect_true(area[["height"]] > 0)
	expect_error(.getDocxTextArea("does-not-exist.docx"), "not found")
})

################################################################################
# testthat::test_file("tests/testthat/test-ReportingHelpers.R")
