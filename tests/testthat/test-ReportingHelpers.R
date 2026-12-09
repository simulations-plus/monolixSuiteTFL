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
	th <- .reportTheme(base = 10)
	expect_s3_class(th, "theme")
	expect_equal(th$axis.line.x.bottom$linewidth, 0.3)
	expect_equal(th$axis.line.y.left$linewidth, 0.3)
	expect_equal(th$text$size, 10)
	expect_equal(th$axis.text$size, 9)
	expect_equal(th$plot.title$size, 11)
	expect_equal(th$text$family, "sans")                              # known to every device
	expect_equal(.reportTheme(font = "Arial")$text$family, "Arial")   # opt-in
})

test_that("pages with the default theme print on a pdf() file device", {
	# "Arial" made pdf() fail with "invalid font type" (review finding)
	f <- withr::local_tempfile(fileext = ".pdf")
	page <- .assemblePages(list(.legendPlot(), .plainPlot()), ncol = 2, nrow = 1,
												 footnote = "Project source: x")[[1]]
	grDevices::pdf(f)
	on.exit(grDevices::dev.off(), add = TRUE)
	expect_no_warning(expect_no_error(print(page)))
})

test_that("tflPalette returns n colors and recycles with a warning", {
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
	# strip relabelled "ID <id>" (connector: "id: <id>")
	b <- suppressWarnings(ggplot2::ggplot_build(panels[[3]]))
	expect_equal(panels[[3]]$facet$params$labeller(b$layout$layout[, "id", drop = FALSE])[[1]],
							 paste("ID", ids[2]))
})

test_that(".idStripLabeller writes subject and occasions", {
	expect_equal(.idStripLabeller(data.frame(id = c("1", "2")))[[1]], c("ID 1", "ID 2"))
	expect_equal(.idStripLabeller(data.frame(id = "1", OCCevid = "2"))[[1]], "ID 1 – OCCevid 2")
	expect_equal(.idStripLabeller(data.frame(id = "1", OCC1 = "2", OCC2 = "3"))[[1]],
							 "ID 1 – OCC1 2 – OCC2 3")
})

test_that(".subjectOccasions lists subjects, and subject-occasion pairs with IOV", {
	withr::local_options(TFLMonolixSuite.verbose = FALSE)
	.ensureProjectLoaded(.localProjectCopy())
	noIov <- .subjectOccasions()
	expect_named(noIov, "id")
	expect_equal(nrow(noIov), 18)

	# IOV project, loaded in place: only read here, nothing is plotted or written
	suppressMessages(.ensureProjectLoaded("test-projects/monolix/prj08_iov2.mlxtran"))
	iov <- .subjectOccasions()
	expect_named(iov, c("id", "OCCevid"))
	expect_equal(nrow(iov), 72)                                       # 36 subjects x 2 occasions
	expect_equal(iov[1:3, ], data.frame(id = c("1", "1", "2"), OCCevid = c("1", "2", "1")))
})

test_that(".plotIndividualFitPanels makes one row per subject and occasion", {
	withr::local_options(TFLMonolixSuite.verbose = FALSE)
	suppressMessages(.ensureProjectLoaded("test-projects/monolix/prj08_iov2.mlxtran"))
	# record what the builder asks the connector for, without plotting: plotting
	# would write chart data into the test project
	calls <- list()
	local_mocked_bindings(
		plotIndividualFits = function(obsName = NULL, settings = list(), preferences = list(), stratify = list()) {
			calls[[length(calls) + 1L]] <<- list(settings = settings, stratify = stratify, preferences = preferences)
			ggplot2::ggplot()
		},
		.package = "lixoftConnectors")

	panels <- .plotIndividualFitPanels(ids = c("2", "1"),
																		 stratify = list(filter = list(list("TREAT", "A")),
																										 individualSelection = list(indices = 5)),
																		 preferences = list(obs = list(color = "black", radius = 2)))
	expect_length(panels, 8)                                          # 2 subjects x 2 occasions x 2 scales
	ids  <- vapply(calls, function(x) x$stratify$individualSelection$ids, character(1))
	occ  <- vapply(calls, function(x) x$stratify$filter[[2]][[2]], character(1))
	ylog <- vapply(calls, function(x) x$settings$ylog, logical(1))
	# order of `ids`, then occasions; linear then semi-log per row
	expect_equal(ids,  c("2", "2", "2", "2", "1", "1", "1", "1"))
	expect_equal(occ,  c("1", "1", "2", "2", "1", "1", "2", "2"))
	expect_equal(ylog, rep(c(FALSE, TRUE), 4))
	expect_null(calls[[1]]$settings$splitOccasions)                   # split by the builder's filter
	# the user's filter is kept, the occasion filter added; individualSelection replaced
	expect_equal(calls[[1]]$stratify$filter, list(list("TREAT", "A"), list("OCCevid", "1")))
	expect_equal(calls[[1]]$stratify$individualSelection, list(ids = "2"))
	# points and curve in the occasion color (same occasion, same color); other user preferences kept
	obsCol <- vapply(calls, function(x) x$preferences$obs$color, character(1))
	fitCol <- vapply(calls, function(x) x$preferences$indivFits$color, character(1))
	expect_equal(obsCol, unname(.occasionColors(c("1", "2"))[occ]))
	expect_equal(fitCol, obsCol)
	expect_equal(calls[[1]]$preferences$obs$radius, 2)
	# legend keys grey: the strip names the occasion
	expect_equal(panels[[1]]$guides$guides$colour$params$override.aes$colour, "grey30")

	# splitOccasions = FALSE: one row per subject, no occasion filter
	calls <- list()
	one <- .plotIndividualFitPanels(ids = c("2", "1"), splitOccasions = FALSE)
	expect_length(one, 4)                                             # 2 subjects x 2 scales
	expect_equal(vapply(calls, function(x) x$stratify$individualSelection$ids, character(1)),
							 c("2", "2", "1", "1"))
	expect_true(all(vapply(calls, function(x) is.null(x$stratify$filter), logical(1))))
	# all occasions on one time axis (connector setting), points colored by occasion
	expect_true(all(vapply(calls, function(x) identical(x$settings$splitOccasions, FALSE), logical(1))))
	expect_equal(calls[[1]]$stratify$color, "OCCevid")
	expect_equal(calls[[1]]$stratify$colors, unname(.occasionColors(c("1", "2"))))
	expect_null(calls[[1]]$preferences$indivFits)                      # one curve color per plot
})

test_that(".colorFitsByOccasion colors the curves like the points of their occasion", {
	# same structure as plotIndividualFits(): points map color to a `color`
	# column, the curve has a fixed color and no color mapping
	pts <- data.frame(time = c(1, 2, 11, 12), obs = c(1, 2, 1, 2), OCCevid = c("1", "1", "2", "2"),
										color = c("#4477AA", "#4477AA", "#228833", "#228833"))
	fit <- data.frame(time = c(1, 2, 11, 12), indivFits = c(1, 2, 1, 2), OCCevid = c("1", "1", "2", "2"),
										group = c(1, 1, 2, 2))
	p <- ggplot2::ggplot() +
		ggplot2::geom_point(data = pts, ggplot2::aes(time, obs, colour = color)) +
		ggplot2::geom_line(data = fit, ggplot2::aes(time, indivFits, group = group, linetype = "indivFits"),
											 colour = "#BA8FC9", linewidth = 0.6) +
		ggplot2::scale_colour_identity(guide = "legend")
	lineColors <- function(p) {
		b <- ggplot2::ggplot_build(p)
		isLine <- vapply(p$layers, function(l) inherits(l$geom, "GeomLine"), logical(1))
		unique(b$data[[which(isLine)]]$colour)
	}
	expect_equal(lineColors(p), "#BA8FC9")                          # before: one color

	p2 <- .colorFitsByOccasion(p, "OCCevid")
	expect_length(p2$layers, 2)                                        # curve replaced, not added
	expect_equal(lineColors(p2), c("#4477AA", "#228833"))
	expect_equal(p2$layers[[2]]$aes_params$linewidth, 0.6)            # line width kept

	# unexpected structure (no curve layer, unknown occasion column): unchanged
	pointsOnly <- ggplot2::ggplot(pts, ggplot2::aes(time, obs, colour = color)) + ggplot2::geom_point()
	expect_identical(.colorFitsByOccasion(pointsOnly, "OCCevid"), pointsOnly)
	expect_identical(.colorFitsByOccasion(p, "OCC"), p)
})

test_that(".occasionColors gives one color per occasion, without red tones", {
	cols <- .occasionColors(c("1", "2", "3"))
	expect_named(cols, c("1", "2", "3"))
	expect_equal(unname(cols), c("#4477AA", "#228833", "#CCBB44"))
	expect_false(any(c("#EE6677", "#CC3311") %in% .occasionColors(as.character(1:10))))
	expect_length(.occasionColors(as.character(1:12)), 12)            # recycled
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
	# as.character(), not deparse(): in interactive sessions (keep.source = TRUE)
	# the expressions carry source references, which deparse() writes out
	axes <- function(p) c(x = as.character(p$labels$x), y = as.character(p$labels$y))

	# 4 parameters -> 6 pairs, lower triangle: (ka, Tlag), (V, Tlag), (V, ka), ...
	all <- suppressWarnings(.plotRandomEffectsCorrelationPanels())
	expect_length(all, 6)
	expect_true(all(vapply(all, inherits, logical(1), what = "ggplot")))
	expect_equal(axes(all[[1]]), c(x = "eta[Tlag]", y = "eta[ka]"))
	expect_equal(axes(all[[3]]), c(x = "eta[ka]",   y = "eta[V]"))

	# selected parameters, in the given order; upper triangle swaps the axes
	sel <- suppressWarnings(.plotRandomEffectsCorrelationPanels(c("V", "Cl", "ka")))
	expect_length(sel, 3)
	expect_equal(axes(sel[[1]]), c(x = "eta[V]", y = "eta[Cl]"))
	up <- suppressWarnings(.plotRandomEffectsCorrelationPanels(c("V", "Cl"), triangle = "upper"))
	expect_equal(axes(up[[1]]), c(x = "eta[Cl]", y = "eta[V]"))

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

test_that(".plotGOFPanels keeps the user's axis titles", {
	withr::local_options(TFLMonolixSuite.verbose = FALSE)
	.ensureProjectLoaded(.localProjectCopy())
	gof <- suppressWarnings(suppressMessages(.plotGOFPanels(
		panels = c("obsVsPred", "pwresTime", "absIwresTime", "iwresTime"), timeUnit = "h",
		settings = list(obsVsPred = list(xlab = "X obs", ylab = "Y obs"),
										residuals = list(ylab = "Y res"),
										absIwres  = list(xlab = "X abs")))))
	labs <- function(p) c(as.character(p$labels$x), as.character(p$labels$y))
	expect_equal(labs(gof[[1]]), c("X obs", "Y obs"))                  # user title wins
	expect_equal(labs(gof[[2]]), c("Time (h)", "Y res"))               # builder x title, user y title
	expect_equal(as.character(gof[[3]]$labels$x), "X abs")
	expect_equal(labs(gof[[4]]), c("Time (h)", "Y res"))
})

test_that(".plotRandomEffectsVsCovariatePanels returns one panel per parameter and covariate", {
	withr::local_options(TFLMonolixSuite.verbose = FALSE)
	.ensureProjectLoaded(.localProjectCopy())
	covPanels <- function(...) suppressWarnings(suppressMessages(.plotRandomEffectsVsCovariatePanels(...)))
	xlab <- function(p) as.character(p$labels$x)
	ylab <- function(p) as.character(p$labels$y)                     # not deparse(), see above

	# PK_run01: 4 random effects; covariates AGE, HEIGHT, WEIGHT (continuous), DOSE, SEX (categorical)
	all <- covPanels()
	expect_length(all, 4 * 5)
	expect_true(all(vapply(all, inherits, logical(1), what = "ggplot")))

	# type filter; order: for each parameter, all covariates
	cont <- covPanels(parameters = c("V", "Cl"), type = "continuous")
	expect_equal(vapply(cont, xlab, character(1)), rep(c("AGE", "HEIGHT", "WEIGHT"), 2))
	expect_equal(vapply(cont, ylab, character(1)),
							 rep(c("eta[V]", "eta[Cl]"), each = 3))
	expect_length(covPanels(type = "categorical"), 4 * 2)

	# explicit covariates, in the given order, with units where given
	sel <- covPanels(parameters = "V", covariates = c("WEIGHT", "SEX"), covariateUnits = c(WEIGHT = "kg"))
	expect_equal(vapply(sel, xlab, character(1)), c("WEIGHT (kg)", "SEX"))
	# readable covariate labels, combined with the unit; a user's settings$xlab wins
	lab <- covPanels(parameters = "V", covariates = c("WEIGHT", "SEX"),
									 covariateUnits = c(WEIGHT = "kg"), covariateLabels = c(WEIGHT = "Body weight"))
	expect_equal(vapply(lab, xlab, character(1)), c("Body weight (kg)", "SEX"))
	own <- covPanels(parameters = "V", covariates = "WEIGHT", settings = list(xlab = "My covariate"))
	expect_equal(xlab(own[[1]]), "My covariate")

	expect_error(.plotRandomEffectsVsCovariatePanels(parameters = "nope"), "No random effect")
	expect_error(.plotRandomEffectsVsCovariatePanels(covariates = "nope"), "Unknown covariate\\(s\\): nope")
})

test_that("random-effect builders use simulated values and the report colors by default", {
	withr::local_options(TFLMonolixSuite.verbose = FALSE)
	.ensureProjectLoaded(.localProjectCopy())
	# record what the builders pass to the connector
	calls <- list()
	record <- function(...) { a <- list(...); calls[[length(calls) + 1L]] <<- a[c("settings", "preferences")]; ggplot2::ggplot() }
	local_mocked_bindings(plotRandomEffectsCorrelation = record, plotParametersVsCovariates = record,
												.package = "lixoftConnectors")
	d <- .tflPlotDefaults()

	.plotRandomEffectsCorrelationPanels(c("V", "Cl"))
	.plotRandomEffectsVsCovariatePanels(parameters = "V", covariates = "SEX")
	expect_length(calls, 2)
	for (cl in calls) expect_equal(cl$settings$indivEstimate, "simulated")
	expect_equal(calls[[1]]$preferences, d["regressionLine"])
	expect_equal(calls[[2]]$preferences, d[c("regressionLine", "boxplotOutlier")])

	# the user can override both
	calls <- list()
	.plotRandomEffectsCorrelationPanels(c("V", "Cl"), settings = list(indivEstimate = "mode"),
																			preferences = list(regressionLine = list(color = "red")))
	expect_equal(calls[[1]]$settings$indivEstimate, "mode")
	expect_equal(calls[[1]]$preferences$regressionLine$color, "red")
	expect_equal(calls[[1]]$preferences$regressionLine$lineWidth, 0.5)   # rest of the default kept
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

	d <- data.frame(x = 1:4, y = 1:4, g = c("Observed", "Observed", "Censored", "Censored"))
	sameShape <- ggplot2::ggplot(d, ggplot2::aes(x, y, shape = g)) + ggplot2::geom_point() +
		ggplot2::scale_shape_manual(values = c(Observed = 16, Censored = 16))
	expect_equal(.legendSize(sameShape), 2)
	fixedColour <- .legendPlot(mtcars[mtcars$cyl != 8, ]) +
		ggplot2::geom_line(colour = "black")
	expect_equal(.legendSize(fixedColour), 2)

	# keys no layer shows in the legend do not count
	hidden <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, colour = factor(carb))) +
		ggplot2::geom_point(show.legend = FALSE)
	expect_equal(.legendSize(hidden), 0)
	hiddenColour <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, colour = factor(carb))) +
		ggplot2::geom_point(show.legend = c(colour = FALSE))
	expect_equal(.legendSize(hiddenColour), 0)
	# ... so the page keeps the visible legend (3 entries), not the hidden one (6 groups)
	page <- .assemblePages(list(hidden, .legendPlot()), ncol = 2, nrow = 1, footnote = FALSE)[[1]]
	expect_equal(vapply(.pagePanels(page), .legendSize, numeric(1)), c(0, 3))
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
	pages <- .assemblePages(rep(list(.plainPlot()), 3), ncol = 1, nrow = 1, footnote = FALSE)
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
