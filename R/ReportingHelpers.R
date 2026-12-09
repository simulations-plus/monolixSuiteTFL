# Helpers for PRESENTING results in a report: theme and palette, source
# footnotes, panel builders, page assembly of multi-panel figures and report
# (Quarto) glue. Functions that generate or retrieve analysis objects live in
# the other files. All functions are internal for now (not exported).
#
# Sections: theme & palette -> source caption -> panel builders ->
#           page assembly -> report glue.

################################################################################
# Theme & palette
################################################################################

#' Report theme for TFL figures
#'
#' Theme elements shared by every figure of a report: font family and sizes,
#' axis lines and ticks, and the style of the source footnote. Add it to a
#' single plot with `+`, or to all panels of an assembled page with `&` (this is
#' done by `.assemblePages()`).
#'
#' The axis lines are set on the most specific theme elements
#' (`axis.line.x.bottom`, `axis.line.y.left`), because the lixoftConnectors
#' plots set those elements themselves (linewidth 0.15) and would otherwise keep
#' a thinner axis than the monolixSuiteTFL plots.
#'
#' @param font Font family of all text. Default `"sans"`, a family every
#'   graphics device knows: Arial on the Windows devices (png, the knitr
#'   default for Word reports), Helvetica in PDF output. A named family such
#'   as `"Arial"` needs a device that finds system fonts (e.g. ragg); the
#'   `pdf()` device fails with "invalid font type" and the Windows `png()`
#'   device warns.
#' @param base Base font size in points. Axis and legend text use `base - 1`,
#'   titles `base + 1`.
#'
#' @return A `ggplot2::theme()` object (not a complete theme, so the theme of
#'   each plot is modified, not replaced).
#' @noRd
.reportTheme <- function(font = "sans", base = 9) {
	axisLine <- ggplot2::element_line(colour = "black", linewidth = 0.3)
	ggplot2::theme(
		text               = ggplot2::element_text(family = font, size = base),
		plot.title         = ggplot2::element_text(size = base + 1, face = "bold"),
		axis.text          = ggplot2::element_text(size = base - 1),
		legend.text        = ggplot2::element_text(size = base - 1),
		axis.line.x.bottom = axisLine,
		axis.line.y.left   = axisLine,
		axis.ticks         = axisLine,
		plot.caption       = ggplot2::element_text(size = 7, face = "italic", hjust = 0)
	)
}

#' Color palette for stratified plots
#'
#' Color-blind safe palette (Paul Tol) for groups in stratified plots. Pass it
#' to the lixoftConnectors plots as `stratify$colors`, e.g.
#' `stratify = list(color = "DOSE", colors = .tflPalette(2))`. Do not add a
#' `scale_colour_*()` to a lixoftConnectors plot instead: the plot maps its own
#' color values, and a new scale shows these values in the legend.
#'
#' @param n Number of colors. `NULL` returns the full palette (12 colors).
#'   More than 12 colors are recycled, with a warning.
#'
#' @return A character vector of hex colors.
#' @noRd
.tflPalette <- function(n = NULL) {
	pal <- c("#4477AA", "#EE6677", "#228833", "#CCBB44", "#66CCEE", "#AA3377",
					 "#BBBBBB", "#EE7733", "#0077BB", "#009988", "#CC3311", "#33BBEE")
	if (is.null(n)) return(pal)
	if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 0)
		stop("`n` must be a single non-negative number.", call. = FALSE)
	if (n > length(pal))
		warning(".tflPalette() has ", length(pal), " colors; ", n,
						" were requested, so colors are recycled.", call. = FALSE)
	rep_len(pal, n)
}

#' Default style of the monolixSuiteTFL plots
#'
#' The values the lixoftConnectors plots use, so that monolixSuiteTFL plots
#' placed next to them in one figure look the same: observations `#4682B4`,
#' censored observations `#D44242`, points of size 1, lines of width 0.5.
#'
#' The random-effect plots of lixoftConnectors get two changes to match this
#' style: a black regression line (like the identity lines) instead of
#' magenta, and boxplot outliers drawn like the points instead of red "+"
#' (red marks censored data and outlier bins elsewhere in a report).
#'
#' @return A named list of preference lists. `regressionLine` and
#'   `boxplotOutlier` are in the lixoftConnectors format (`lineWidth`,
#'   `lineType`), the others in the format of the `preferences` arguments of
#'   the monolixSuiteTFL plot functions.
#' @noRd
.tflPlotDefaults <- function() {
	list(
		point              = list(color = "#4682B4", size = 1),
		censored           = list(color = "#D44242", size = 1),
		empPercentile      = list(color = "#4682B4", linewidth = 0.5),
		predPercentile     = list(color = "#000000", linewidth = 0.5, linetype = "dashed"),
		outlier            = list(color = "#FF0000", size = 2),
		identityLine       = list(color = "#000000", linewidth = 0.5),
		confidenceInterval = list(color = "#000000", linewidth = 0.5, linetype = "dashed"),
		regressionLine     = list(color = "#000000", lineWidth = 0.5, lineType = "solid"),
		boxplotOutlier     = list(color = "#4682B4", size = 1, shape = 19),
		axisLinewidth      = 0.3
	)
}

#' Axis label with unit
#'
#' @param label Axis label.
#' @param unit Unit, or `NULL`/`NA`/`""` for none.
#' @return `"label (unit)"`, or `label` when there is no unit.
#' @noRd
.withUnit <- function(label, unit = NULL) {
	if (is.null(unit) || length(unit) == 0 || is.na(unit[1]) || !nzchar(unit[1])) return(label)
	paste0(label, " (", unit[1], ")")
}

################################################################################
# Source caption
################################################################################

#' Source footnote for figures and tables
#'
#' The single place where the source footnote of figures and tables is built:
#' `Project source: <project>` and `Script source: <script>`, one per line.
#' `.assemblePages()` adds it to every page by default. Use it directly for a
#' single plot (`+ labs(caption = .sourceCaption())`) or as a footnote of a
#' table.
#'
#' @param projectSource Project the object is based on. Default (`NULL`): the
#'   directory of the project currently loaded in lixoftConnectors.
#' @param scriptSource Script that produced the object. Default (`NULL`): the
#'   script being run, sourced or rendered (for a Quarto report, the `.qmd`).
#'
#' @return A single string with the lines separated by `"\n"`, or `NULL` when
#'   neither source is known.
#' @noRd
.sourceCaption <- function(projectSource = NULL, scriptSource = NULL) {
	if (is.null(projectSource) && requireNamespace("lixoftConnectors", quietly = TRUE))
		projectSource <- tryCatch(suppressMessages(lixoftConnectors::getProjectSettings()$directory),
															error = function(e) NULL)
	if (is.null(scriptSource))
		scriptSource <- tryCatch(.getRScriptPath(), error = function(e) NULL)
	ok <- function(x) !is.null(x) && length(x) == 1 && !is.na(x) && nzchar(x)
	lines <- c(if (ok(projectSource)) paste0("Project source: ", projectSource),
						 if (ok(scriptSource))  paste0("Script source: ", scriptSource))
	if (!length(lines)) return(NULL)
	paste(lines, collapse = "\n")
}

################################################################################
# Panel builders
################################################################################
# Each builder returns a list of ggplots (panels) for .assemblePages(), in
# order they are placed on the page (row by row). Convention for all builders:
# besides their own arguments, `settings`, `stratify` and `preferences` lists
# are merged over the builder's defaults and passed to the plot function ->
# report can change any setting of the underlying plot.

#' Merge the argument lists of a panel builder
#'
#' The merge order of the builder convention: the builder's defaults, then the
#' user's list, then what the builder always sets (e.g. `ylog` from `scales`).
#' The user can change every default, but not the fixed values.
#'
#' @param defaults Builder defaults.
#' @param user List given by the user (`settings`, `stratify` or
#'   `preferences`).
#' @param fixed Values the builder always sets.
#' @return The merged list.
#' @noRd
.panelArgs <- function(defaults = list(), user = list(), fixed = list()) {
	utils::modifyList(utils::modifyList(defaults, user %||% list()), fixed)
}

#' params with a random effect
#'
#' Individual params with inter-individual variability (random effect at
#' the subject level) in the loaded Monolix project, in model order.
#'
#' @return A character vector of param names, e.g. `c("ka", "V", "Cl")`.
#' @noRd
.randomEffectParameters <- function() {
	vm <- lixoftConnectors::getIndividualParameterModel()$variability$id
	names(vm)[unlist(vm)]
}

#' Subjects and occasions of the loaded project
#'
#' One row per subject, or per subject and occasion when the model has
#' inter-occasion variability (IOV), in data order. The occasion columns are
#' the variability levels below the subject (e.g. `OCCevid`), as named in the
#' table of individual parameters.
#'
#' @return A data frame of character columns: `id`, then one column per
#'   occasion level (none without IOV).
#' @noRd
.subjectOccasions <- function() {
	ip      <- lixoftConnectors::getEstimatedIndividualParameters()[[1]]
	levels  <- names(lixoftConnectors::getIndividualParameterModel()$variability)
	occCols <- intersect(setdiff(levels, "id"), names(ip))
	out     <- unique(ip[, c("id", occCols), drop = FALSE])
	out[]   <- lapply(out, as.character)
	rownames(out) <- NULL
	out
}

#' Colors for occasions in individual-fit panels
#'
#' `.tflPalette()` without its red tones, which are too close to the red of the
#' censored intervals (`#D44242`).
#'
#' @param levels Occasion values, in the order the colors are assigned.
#' @return A named character vector of colors, one per level (recycled
#'   beyond 10 levels).
#' @noRd
.occasionColors <- function(levels) {
	pal <- setdiff(.tflPalette(), c("#EE6677", "#CC3311"))
	stats::setNames(rep_len(pal, length(levels)), levels)
}

#' Color the individual-fit curves by occasion
#'
#' With `splitOccasions = FALSE`, `plotIndividualFits()` colors obs points by
#' occ (`stratify$color`), but draws all curves in one fixed color. This
#' replaces curve layer by same curve colored like obs points of its
#' occ: the occ -> color pairs are read from the points layer (its
#' `color` column), so curves and points always match, and the legend shows a
#' point and a line per occasion.
#'
#' Relies on the connector's plot structure (points layer mapping `colour` with
#' a `color` column; curve layer with `time`, `indivFits`, `group` and the
#' occasion column). If it is not found, `p` is returned unchanged, i.e. the
#' curves keep the connector's single color.
#'
#' @param p A ggplot from `plotIndividualFits()` with occasions colored.
#' @param occCol Name of the occasion column, e.g. `"OCCevid"`.
#' @return `p` with the curves colored by occasion.
#' @noRd
.colorFitsByOccasion <- function(p, occCol) {
	lyrData <- function(l) if (is.data.frame(l$data)) l$data else p$data
	isPt  <- vapply(p$layers, function(l)
		inherits(l$geom, "GeomPoint") && "colour" %in% names(l$mapping), logical(1))
	isFit <- vapply(p$layers, function(l)
		inherits(l$geom, "GeomLine") && "y" %in% names(l$mapping) &&
			identical(rlang::as_label(l$mapping$y), "indivFits"), logical(1))
	if (!any(isPt) || !any(isFit)) return(p)

	pts <- lyrData(p$layers[[which(isPt)[1]]])
	k   <- which(isFit)[1]
	fit <- p$layers[[k]]
	d   <- lyrData(fit)
	if (!all(c(occCol, "color") %in% names(pts)) ||
			!all(c(occCol, "time", "indivFits", "group") %in% names(d)))
		return(p)

	# occasion -> color, as the connector assigned it to the points
	key <- unique(pts[, c(occCol, "color"), drop = FALSE])
	d$color <- key$color[match(as.character(d[[occCol]]), as.character(key[[occCol]]))]
	lw <- fit$aes_params$linewidth %||% fit$aes_params$size %||% 0.6

	p$layers <- p$layers[-k]
	p + ggplot2::geom_line(data = d,
												 ggplot2::aes(x = .data$time, y = .data$indivFits, group = .data$group,
												 						 linetype = "indivFits", colour = .data$color),
												 linewidth = lw)
}

#' Strip label of an individual-fit panel
#'
#' Labeller for the facet strip of `plotIndividualFits()`: "ID 1", or with
#' occasions "ID 1 – OCCevid 2" (instead of the connector's "id, OCCevid: 1, 2").
#'
#' @param labels Data frame of facet values (`id`, occasion columns).
#' @return A list with one character vector, as ggplot2 labellers return.
#' @noRd
.idStripLabeller <- function(labels) {
	txt <- paste0("ID ", labels[["id"]])
	for (oc in setdiff(names(labels), "id"))
		txt <- paste0(txt, " ", intToUtf8(0x2013L), " ", oc, " ", labels[[oc]])   # en dash, ASCII-only code
	list(txt)
}

#' Relabel the subject strip of an individual-fit panel
#'
#' Re-adds the panel's `facet_wrap()` with the same facets and free scales, and
#' `.idStripLabeller()` as labeller. Plots without a wrapped facet are returned
#' unchanged.
#'
#' @param p A ggplot from `plotIndividualFits()`.
#' @return `p` with the relabelled strip.
#' @noRd
.relabelIdStrip <- function(p) {
	if (!inherits(p$facet, "FacetWrap")) return(p)
	fp     <- p$facet$params
	scales <- if (isTRUE(fp$free$x) && isTRUE(fp$free$y)) "free"
						else if (isTRUE(fp$free$x)) "free_x"
						else if (isTRUE(fp$free$y)) "free_y"
						else "fixed"
	p + ggplot2::facet_wrap(fp$facets, scales = scales, labeller = .idStripLabeller)
}

#' Individual fit panels
#'
#' One panel per subject and scale, in the order subject 1 linear, subject 1
#' semi-log, subject 2 linear, ... With `.assemblePages(ncol = 2)` and
#' `colHeaders = c("Linear scale", "Semi-log scale")`, every row shows one
#' subject on both scales.
#'
#' With inter-occasion variability, one row per subject and occasion: subject 1
#' occasion 1, subject 1 occasion 2, subject 2 occasion 1, ... The strip above
#' each panel reads "ID 1" or "ID 1 – OCCevid 2". Points and curve of each
#' panel have the color of its occasion (the same occasion has the same color
#' in every panel; with nested occasions, the innermost level), and the legend
#' keys are grey, so the page legend reads "Observed data / Individual fits"
#' whichever panel provides it. With `splitOccasions = FALSE`, one row per
#' subject: each panel shows all occasions on one time axis, with points and
#' curves colored by occasion (same colors) and the occasions in the legend.
#'
#' @param ids Subject ids to plot, each with all its occasions. `NULL`
#'   (default): all subjects.
#' @param splitOccasions With occasions: `TRUE` (default) one row per subject
#'   and occasion, `FALSE` one row per subject with all its occasions in each
#'   panel. Ignored without occasions.
#' @param timeUnit,concUnit Units for the axis titles, e.g. `"h"` and
#'   `"mg/L"`. `NULL`: no unit.
#' @param analyte Name of the analyte for the y-axis title, e.g.
#'   `"GBR 12909"`. `NULL`: the observation name.
#' @param scales Scales per subject, in this order: `"linear"`, `"semilog"`,
#'   or both (default).
#' @param obsName Observation to plot (lixoftConnectors `obsName`). `NULL`: the
#'   first observation.
#' @param settings,stratify,preferences Lists merged over the defaults and
#'   passed to `lixoftConnectors::plotIndividualFits()`. Default settings:
#'   `grid = FALSE`, `legend = TRUE` and the axis titles from the units. `ylog`
#'   is set by `scales`, and `stratify$individualSelection` by `ids` (it
#'   replaces a user's `individualSelection`). With occasions and
#'   `splitOccasions = TRUE`, the occasion filter is added to a user's
#'   `stratify$filter` (a list of pairs), and the occasion color replaces
#'   `preferences$obs$color` and `preferences$indivFits$color`. With
#'   `splitOccasions = FALSE`, the connector setting `splitOccasions = FALSE`
#'   and `stratify$color` / `stratify$colors` (the occasion) are set.
#'
#' @return A list of ggplots: (number of subject-occasion rows) x
#'   `length(scales)`.
#' @noRd
.plotIndividualFitPanels <- function(ids = NULL, timeUnit = NULL, concUnit = NULL,
																		 analyte = NULL, scales = c("linear", "semilog"),
																		 splitOccasions = TRUE, obsName = NULL,
																		 settings = list(), stratify = list(),
																		 preferences = list()) {
	.checkLixoftConnectors(requireInitialized = TRUE)
	scales <- match.arg(scales, c("linear", "semilog"), several.ok = TRUE)

	allPairs <- .subjectOccasions()
	occAll   <- setdiff(names(allPairs), "id")          # occasion columns of the project
	split    <- length(occAll) > 0 && isTRUE(splitOccasions)
	together <- length(occAll) > 0 && !isTRUE(splitOccasions)
	# split: one row per subject and occasion; otherwise one row per subject
	pairs   <- if (split) allPairs else unique(allPairs[, "id", drop = FALSE])
	occCols <- setdiff(names(pairs), "id")
	allIds  <- unique(pairs$id)
	ids     <- if (is.null(ids)) allIds else as.character(ids)
	unknown <- setdiff(ids, allIds)
	if (length(unknown))
		stop("Unknown subject id(s): ", paste(unknown, collapse = ", "), call. = FALSE)
	# rows in the order of `ids`, occasions in data order within each subject
	rows <- pairs[pairs$id %in% ids, , drop = FALSE]
	rows <- rows[order(match(rows$id, ids)), , drop = FALSE]
	# one color per occasion (innermost level), the same in every panel and layout
	colorCol  <- if (length(occAll)) occAll[length(occAll)] else NULL
	occColors <- if (!is.null(colorCol)) .occasionColors(unique(allPairs[[colorCol]])) else NULL

	if (is.null(analyte))
		analyte <- obsName %||% unlist(lixoftConnectors::getObservationInformation()$name)[1]
	defaults <- list(grid = FALSE, legend = TRUE,
									 xlab = .withUnit("Time", timeUnit),
									 ylab = .withUnit(analyte, concUnit))

	panels <- list()
	for (k in seq_len(nrow(rows))) {
		# set, not merged: a user's individualSelection$indices would take
		# precedence over ids, and unnamed filter lists cannot be merged
		strat <- .panelArgs(user = stratify)
		strat$individualSelection <- list(ids = rows$id[k])
		prefs <- .panelArgs(user = preferences)
		fixed <- list()
		if (split) {
			# this occasion only; points and curve in its color
			strat$filter <- c(strat$filter, lapply(occCols, function(oc) list(oc, rows[[oc]][k])))
			col   <- occColors[[rows[[colorCol]][k]]]
			prefs <- .panelArgs(prefs, fixed = list(obs = list(color = col), indivFits = list(color = col)))
		}
		if (together) {
			# all occasions on one time axis; points colored by occasion
			fixed <- list(splitOccasions = FALSE)
			strat$color  <- colorCol
			strat$colors <- unname(occColors)
		}
		for (sc in scales) {
			p <- lixoftConnectors::plotIndividualFits(
				obsName     = obsName,
				settings    = .panelArgs(defaults, settings, c(fixed, list(ylog = sc == "semilog"))),
				preferences = prefs,
				stratify    = strat)
			p <- .relabelIdStrip(p)
			if (split)      # neutral legend keys: the strip names the occasion
				p <- p + ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(colour = "grey30")))
			if (together)   # curves like their points; occasion keys without the "Observed data" title
				p <- .colorFitsByOccasion(p, colorCol) +
					ggplot2::guides(colour = ggplot2::guide_legend(title = NULL))
			panels[[length(panels) + 1L]] <- p
		}
	}
	panels
}

#' Random-effect correlation panels
#'
#' One scatter plot per pair of random effects, for the lower (or upper)
#' triangle of the correlation matrix: (2, 1), (3, 1), (3, 2), (4, 1), ...
#' Assemble them with `.assemblePages()`, e.g. 2 x 3 per page.
#'
#' @param parameters params whose random effects are plotted, in this
#'   order. `NULL` (default): all params with a random effect.
#' @param triangle `"lower"` (default): the later param on the y-axis,
#'   e.g. eta(ka) vs eta(Tlag); `"upper"`: the axes swapped.
#' @param settings,stratify,preferences Lists merged over the defaults and
#'   passed to `lixoftConnectors::plotRandomEffectsCorrelation()`. Default
#'   settings: `grid = FALSE`, `legend = TRUE`, `indivEstimate = "simulated"`
#'   (random effects sampled from the conditional distributions, not affected
#'   by shrinkage; use the same in all random-effect plots of a report).
#'   Default preferences: black regression line (`.tflPlotDefaults()`).
#'
#' @return A list of ggplots, `n * (n - 1) / 2` long for `n` params.
#' @noRd
.plotRandomEffectsCorrelationPanels <- function(parameters = NULL,
																								triangle = c("lower", "upper"),
																								settings = list(), stratify = list(),
																								preferences = list()) {
	.checkLixoftConnectors(requireInitialized = TRUE)
	triangle <- match.arg(triangle)

	withRE     <- .randomEffectParameters()
	parameters <- if (is.null(parameters)) withRE else as.character(parameters)
	unknown    <- setdiff(parameters, withRE)
	if (length(unknown))
		stop("No random effect for parameter(s): ", paste(unknown, collapse = ", "),
				 ". Parameters with a random effect: ", paste(withRE, collapse = ", "), call. = FALSE)
	if (length(parameters) < 2)
		stop("At least 2 parameters with a random effect are needed for correlation panels.",
				 call. = FALSE)

	defaults <- list(grid = FALSE, legend = TRUE, indivEstimate = "simulated")
	defPrefs <- .tflPlotDefaults()["regressionLine"]
	panels <- list()
	for (r in seq_along(parameters)[-1]) {
		for (cc in seq_len(r - 1L)) {
			rowPar <- parameters[r]; colPar <- parameters[cc]
			if (triangle == "upper") { tmp <- rowPar; rowPar <- colPar; colPar <- tmp }
			panels[[length(panels) + 1L]] <- lixoftConnectors::plotRandomEffectsCorrelation(
				parametersRows    = rowPar,
				parametersColumns = colPar,
				settings          = .panelArgs(defaults, settings),
				preferences       = .panelArgs(defPrefs, preferences),
				stratify          = .panelArgs(user = stratify))
		}
	}
	panels
}

# goodness-of-fit panel keys, in the default order (4 rows x 2 columns)
.gofPanelKeys <- c("obsVsPred", "obsVsPredLog", "pwresTime", "pwresPred",
									 "iwresTime", "iwresPred", "absIwresTime", "absIwresPred")

#' Goodness-of-fit panels
#'
#' The goodness-of-fit panels of a model, in the order given by `panels`.
#' The default order fills a 4 x 2 page (`.assemblePages(ncol = 2, nrow = 4)`):
#'
#' | key | panel | plot function |
#' |---|---|---|
#' | `obsVsPred`    | observations vs individual predictions | `plotObservationsVsPredictions()` |
#' | `obsVsPredLog` | the same, log-log | `plotObservationsVsPredictions()` |
#' | `pwresTime`    | PWRES vs time | `plotResidualsScatterPlot()` |
#' | `pwresPred`    | PWRES vs population predictions | `plotResidualsScatterPlot()` |
#' | `iwresTime`    | IWRES vs time | `plotResidualsScatterPlot()` |
#' | `iwresPred`    | IWRES vs individual predictions | `plotResidualsScatterPlot()` |
#' | `absIwresTime` | \|IWRES\| vs time | `plotAbsIWRESScatterPlot()` |
#' | `absIwresPred` | \|IWRES\| vs individual predictions | `plotAbsIWRESScatterPlot()` |
#'
#' @param panels Panel keys (see table), in the order of the panels.
#' @param timeUnit,concUnit Units for the axis titles, e.g. `"h"` and
#'   `"mg/L"`. `NULL`: no unit.
#' @param percentiles If `TRUE` (default), the residual panels show the
#'   empirical and the predicted percentiles.
#' @param nbBins Number of bins for the percentiles, the same in all residual
#'   panels (default 10, the lixoftConnectors default).
#' @param outliers If `TRUE`, the residual panels mark the bins whose empirical
#'   percentile is outside its prediction interval (default `FALSE`: the
#'   monolixSuiteTFL plot cannot draw the connector's marker yet).
#' @param obsName Observation to plot. `NULL`: the first observation.
#' @param settings,preferences One list per plot type, each merged over the
#'   defaults: `list(obsVsPred = list(...), residuals = list(...),
#'   absIwres = list(...))`. The plot functions accept different settings, so
#'   one list for all panels is not possible. Default settings: `grid = FALSE`,
#'   `legend = TRUE`; residual panels also percentiles, bins and outliers from
#'   the arguments above. The log-log panel always has log axes. An `xlab` or
#'   `ylab` in a list replaces the builder's axis title (with units) for the
#'   panels of that type.
#' @param stratify Merged and passed to all panels.
#'
#' @return A list of ggplots, one per key in `panels`.
#' @noRd
.plotGOFPanels <- function(panels = .gofPanelKeys, timeUnit = NULL, concUnit = NULL,
													 percentiles = TRUE, nbBins = 10, outliers = FALSE,
													 obsName = NULL, settings = list(), stratify = list(),
													 preferences = list()) {
	.checkLixoftConnectors(requireInitialized = TRUE)
	panels <- match.arg(panels, .gofPanelKeys, several.ok = TRUE)
	types  <- c("obsVsPred", "residuals", "absIwres")
	for (arg in c("settings", "preferences")) {
		bad <- setdiff(names(get(arg)), types)
		if (length(bad))
			stop("`", arg, "` takes one list per plot type (", paste(types, collapse = ", "),
					 "), not: ", paste(bad, collapse = ", "), call. = FALSE)
	}

	xTime  <- .withUnit("Time", timeUnit)
	xIpred <- .withUnit("Individual predictions", concUnit)
	xPpred <- .withUnit("Population predictions", concUnit)

	base  <- list(grid = FALSE, legend = TRUE)
	resid <- c(base, list(empPercentiles = percentiles, predPercentiles = percentiles,
												outlierDots = outliers, outlierAreas = FALSE,
												binsSettings = list(is.fixedNbBins = TRUE, nbBins = nbBins)))
	st <- list(obsVsPred = .panelArgs(base, settings$obsVsPred),
						 residuals = .panelArgs(resid, settings$residuals),
						 absIwres  = .panelArgs(c(resid, list(footnote = FALSE)), settings$absIwres))
	pr    <- function(type) .panelArgs(user = preferences[[type]])
	strat <- .panelArgs(user = stratify)

	obsVsPred <- function(log)
		lixoftConnectors::plotObservationsVsPredictions(
			obsName = obsName, settings = .panelArgs(st$obsVsPred, fixed = list(xlog = log, ylog = log)),
			preferences = pr("obsVsPred"), stratify = strat)
	resPlot <- function(res, x)
		lixoftConnectors::plotResidualsScatterPlot(
			obsName = obsName, residuals = res, xaxis = x, settings = st$residuals,
			preferences = pr("residuals"), stratify = strat)
	absPlot <- function(x)
		plotAbsIWRESScatterPlot(obsName = obsName, xaxis = x, settings = st$absIwres,
														preferences = pr("absIwres"), stratify = strat)

	# axis titles: the user's xlab / ylab of the plot type win over the builder's
	# (with units); no y default keeps the plot's own y title (PWRES, IWRES, ...)
	addLabs <- function(p, type, x, y = NULL) {
		x <- settings[[type]]$xlab %||% x
		y <- settings[[type]]$ylab %||% y
		p <- p + ggplot2::xlab(x)
		if (!is.null(y)) p <- p + ggplot2::ylab(y)
		p
	}

	make <- function(key) switch(key,
		obsVsPred    = addLabs(obsVsPred(FALSE), "obsVsPred", xIpred,
													 .withUnit("Observations", concUnit)),
		obsVsPredLog = addLabs(obsVsPred(TRUE), "obsVsPred",
													 .withUnit("log(Individual predictions)", concUnit),
													 .withUnit("log(Observations)", concUnit)),
		pwresTime    = addLabs(resPlot("pop",   "time"),       "residuals", xTime),
		pwresPred    = addLabs(resPlot("pop",   "prediction"), "residuals", xPpred),
		iwresTime    = addLabs(resPlot("indiv", "time"),       "residuals", xTime),
		iwresPred    = addLabs(resPlot("indiv", "prediction"), "residuals", xIpred),
		absIwresTime = addLabs(absPlot("time"),                "absIwres",  xTime),
		absIwresPred = addLabs(absPlot("prediction"),          "absIwres",  xIpred))
	lapply(panels, make)
}

#' Random effects vs covs panels
#'
#' 1 panel per RE and cov: a scatter plot for a continuous
#' cov, a boxplot for a categorical. Order: for each param, all
#' covs --> with `ncol` = nb of covs, every row of the page is
#' 1 param.  lixoftConnectors draws several pairs as one combined grob
#' (not a ggplot), which `.assemblePages()` cannot arrange; --> 1 call per
#' pair.
#'
#' @param parameters params whose random effects are plotted. `NULL`
#'   (default): all params with a random effect.
#' @param covariates covs, in this order. `NULL` (default): all
#'   covs of the types in `type`.
#' @param type cov types used when `covariates` is `NULL`:
#'   `"continuous"`, `"categorical"`, or both (default).
#' @param covariateUnits Named units for the x-axis titles, e.g.
#'   `c(WT = "kg", AGE = "years")`. covs without a unit get none.
#' @param covariateLabels Named labels for the x-axis titles, e.g.
#'   `c(WT = "Body weight")`, combined with the unit to "Body weight (kg)".
#'   covs without a label keep their name.
#' @param settings,stratify,preferences Lists merged over the defaults and
#'   passed to `lixoftConnectors::plotParametersVsCovariates()`. Default
#'   settings: `grid = FALSE`, `legend = TRUE`, `indivEstimate = "simulated"`
#'   (as in `.plotRandomEffectsCorrelationPanels()`). `parameterType` is always
#'   `"randomEffect"`. A `settings$xlab` replaces the x-axis title of every
#'   panel (use `covariateLabels` for one title per covariate). Default
#'   preferences: black regression line, boxplot outliers drawn like the points
#'   (`.tflPlotDefaults()`).
#'
#' @return A list of ggplots, `length(parameters) * length(covariates)` long.
#' @noRd
.plotRandomEffectsVsCovariatePanels <- function(parameters     = NULL,
																								covariates     = NULL,
																								type           = c("continuous", "categorical"),
																								covariateUnits = NULL,
																								covariateLabels = NULL,
																								settings       = list(),
																								stratify       = list(),
																								preferences    = list()) {
	.checkLixoftConnectors(requireInitialized = TRUE)
	type <- match.arg(type, c("continuous", "categorical"), several.ok = TRUE)

	withRE     <- .randomEffectParameters()
	parameters <- if (is.null(parameters)) withRE else as.character(parameters)
	unknown    <- setdiff(parameters, withRE)
	if (length(unknown))
		stop("No random effect for parameter(s): ", paste(unknown, collapse = ", "),
				 ". Parameters with a random effect: ", paste(withRE, collapse = ", "), call. = FALSE)

	covTypes <- unlist(lixoftConnectors::getCovariateInformation()$type)
	if (is.null(covariates)) {
		covariates <- names(covTypes)[covTypes %in% type]
		if (!length(covariates))
			stop("The project has no ", paste(type, collapse = " or "), " covariates.", call. = FALSE)
	} else {
		covariates <- as.character(covariates)
		unknown    <- setdiff(covariates, names(covTypes))
		if (length(unknown))
			stop("Unknown covariate(s): ", paste(unknown, collapse = ", "),
					 ". Covariates: ", paste(names(covTypes), collapse = ", "), call. = FALSE)
	}

	defaults <- list(grid = FALSE, legend = TRUE, indivEstimate = "simulated")
	defPrefs <- .tflPlotDefaults()[c("regressionLine", "boxplotOutlier")]
	fixed    <- list(parameterType = "randomEffect")
	panels   <- list()
	for (par in parameters) {
		for (cv in covariates) {
			p <- lixoftConnectors::plotParametersVsCovariates(
				parameters  = par,
				covariates  = cv,
				settings    = .panelArgs(defaults, settings, fixed),
				preferences = .panelArgs(defPrefs, preferences),
				stratify    = .panelArgs(user = stratify))
			unit  <- if (cv %in% names(covariateUnits))  covariateUnits[[cv]]  else NULL
			label <- if (cv %in% names(covariateLabels)) covariateLabels[[cv]] else cv
			# a user's settings$xlab wins over the builder's title
			panels[[length(panels) + 1L]] <- p + ggplot2::xlab(settings$xlab %||% .withUnit(label, unit))
		}
	}
	panels
}

################################################################################
# Page assembly
################################################################################

# aesthetics that can produce a legend
.legendAesthetics <- c("colour", "fill", "shape", "linetype", "linewidth", "size", "alpha")

#' Remove all legends from a panel
#' @param p A ggplot.
#' @return `p` without legend guides.
#' @noRd
.noLegend <- function(p) {
	p + ggplot2::guides(colour = "none", fill = "none", shape = "none", linetype = "none",
											linewidth = "none", size = "none", alpha = "none")
}

#' Number of legend entries a panel draws
#'
#' Counts, over all scales with a legend, the scale's breaks after the plot is
#' built, i.e. its legend keys. Breaks, not drawn values: two keys drawn with
#' the same value (e.g. observed and censored data, both shape 16) count twice,
#' and fixed layer colours are not counted. Scales whose legend is switched off
#' (scale guide, `guides()` or `legend.position = "none"`) are not counted, nor
#' scales that no layer shows in the legend (`show.legend = FALSE`, also per
#' aesthetic). Used by `.assemblePages()` with `legendFrom = "auto"` to keep
#' the most complete legend.
#'
#' @param p A ggplot.
#' @return An integer; 0 when the plot cannot be built.
#' @noRd
.legendSize <- function(p) {
	if (!inherits(p, "ggplot")) return(0L)
	if (identical(p$theme$legend.position, "none")) return(0L)
	b <- tryCatch(suppressMessages(suppressWarnings(ggplot2::ggplot_build(p))),
								error = function(e) NULL)
	if (is.null(b)) return(0L)
	plotGuides <- tryCatch(p$guides$guides, error = function(e) NULL)
	off <- function(aes) {
		g <- plotGuides[[aes]]
		!is.null(g) && (identical(g, "none") || inherits(g, "GuideNone"))
	}
	# whether a layer maps one of `aes` and shows it in the legend
	# (show.legend: NA = default, TRUE, FALSE, or named per aesthetic)
	shownBy <- function(l, aes) {
		mapped <- c(names(l$mapping), if (isTRUE(l$inherit.aes)) names(p$mapping))
		aes    <- intersect(aes, mapped)
		if (!length(aes)) return(FALSE)
		sl <- l$show.legend
		if (is.null(sl) || length(sl) == 0) return(TRUE)
		if (is.null(names(sl))) return(!isFALSE(sl[1]))
		any(vapply(aes, function(a) !isFALSE(unname(sl[a])), logical(1)))
	}
	n <- 0L
	for (sc in b$plot$scales$scales) {
		aes <- intersect(sc$aesthetics, .legendAesthetics)
		if (!length(aes)) next
		if (identical(sc$guide, "none") || inherits(sc$guide, "GuideNone") ||
				any(vapply(aes, off, logical(1)))) next
		if (!any(vapply(p$layers, shownBy, logical(1), aes = aes))) next
		breaks <- tryCatch(sc$get_breaks(), error = function(e) NULL)
		n <- n + sum(!is.na(breaks))
	}
	n
}

#' Column header on a panel
#' @param p A ggplot.
#' @param txt Header text.
#' @return `p` with `txt` as its centred title.
#' @noRd
.colHeader <- function(p, txt) {
	p + ggplot2::ggtitle(txt) + ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5))
}

#' Fill a page with empty panels
#' @param pp List of panels of one page.
#' @param perPage Number of panels per page.
#' @return `pp`, completed with `patchwork::plot_spacer()` up to `perPage`.
#' @noRd
.padPage <- function(pp, perPage) {
	if (length(pp) >= perPage) return(pp)
	c(pp, rep(list(patchwork::plot_spacer()), perPage - length(pp)))
}

#' Assemble panels into report pages
#'
#' One assembly function for every multi-panel figure of a report: individual
#' fits over several pages, a goodness-of-fit grid, random-effect correlations,
#' or a single faceted plot such as the QQ-plots. Panels are placed row by row
#' in a grid of `ncol` x `nrow` per page. Every page gets
#' * one legend, at the bottom and horizontal, taken from one panel;
#' * the same panel size: when the figure needs several pages, the last page is
#'   filled with empty panels;
#' * the column headers on its first row, when given;
#' * the report theme and the source footnote.
#'
#' The default is no title in the figure: in a report, the heading above the
#' figure is its title.
#'
#' @param panels A list of ggplots, or a single ggplot (e.g. a faceted plot,
#'   assembled with `ncol = 1, nrow = 1`).
#' @param ncol,nrow Grid of panels per page.
#' @param legendFrom Which panel of each page provides the legend:
#'   `"auto"` (default) takes the panel with the most legend entries, a number
#'   takes that panel (position on the page), `NULL` shows no legend.
#' @param colHeaders Optional column headers (e.g.
#'   `c("Linear scale", "Semi-log scale")`), shown on the first row of every
#'   page. Recycled over the columns.
#' @param shareAxisTitles If `TRUE`, identical axis titles are shown once per
#'   page instead of on every panel.
#' @param title Optional title shown on every page.
#' @param footnote `TRUE` (default) adds `.sourceCaption()`, `FALSE` adds no
#'   footnote, a string is used as the footnote.
#' @param theme Theme added to all panels, default `.reportTheme()`.
#'
#' @return A list of pages, each a patchwork object. Print one page with
#'   `pages[[1]]`; print all pages of a report with `.printPages()`.
#' @noRd
.assemblePages <- function(panels, ncol = 2, nrow = 3, legendFrom = "auto",
													 colHeaders = NULL, shareAxisTitles = FALSE, title = NULL,
													 footnote = TRUE, theme = .reportTheme()) {
	if (inherits(panels, "ggplot")) panels <- list(panels)
	if (!is.list(panels) || !length(panels) ||
			!all(vapply(panels, inherits, logical(1), what = "ggplot")))
		stop("`panels` must be a ggplot or a non-empty list of ggplots.", call. = FALSE)
	for (a in c("ncol", "nrow")) {
		v <- get(a)
		if (!is.numeric(v) || length(v) != 1 || is.na(v) || v < 1)
			stop("`", a, "` must be a single number >= 1.", call. = FALSE)
	}
	if (!is.null(legendFrom) && !identical(legendFrom, "auto") &&
			!(is.numeric(legendFrom) && length(legendFrom) == 1 && !is.na(legendFrom) && legendFrom >= 1))
		stop("`legendFrom` must be \"auto\", a panel number or NULL.", call. = FALSE)

	caption <- if (isTRUE(footnote)) .sourceCaption()
						 else if (is.character(footnote)) paste(footnote, collapse = "\n")
						 else NULL

	perPage <- ncol * nrow
	idx     <- split(seq_along(panels), ceiling(seq_along(panels) / perPage))
	pages   <- lapply(idx, function(ii) {
		pp <- panels[ii]
		if (!is.null(colHeaders))
			for (k in seq_len(min(ncol, length(pp))))
				pp[[k]] <- .colHeader(pp[[k]], colHeaders[(k - 1) %% length(colHeaders) + 1])
		keep <- if (is.null(legendFrom)) 0L
						else if (identical(legendFrom, "auto")) which.max(vapply(pp, .legendSize, numeric(1)))
						else min(legendFrom, length(pp))
		pp <- Map(function(p, k) if (k == keep) p else .noLegend(p), pp, seq_along(pp))
		if (length(panels) > perPage) pp <- .padPage(pp, perPage)
		layout <- patchwork::plot_layout(ncol = ncol, guides = "collect",
																		 axis_titles = if (shareAxisTitles) "collect" else "keep")
		(patchwork::wrap_plots(pp) + layout +
				patchwork::plot_annotation(title = title, caption = caption)) &
			theme &
			ggplot2::theme(legend.position = "bottom", legend.direction = "horizontal")
	})
	unname(pages)
}

################################################################################
# Report glue
################################################################################

#' Print the pages of a figure in a Quarto report
#'
#' Prints every page returned by `.assemblePages()`, with a page break between
#' pages but not after the last one. The chunk needs the option
#' `results: asis`, and should have no `fig-cap` or `fig-` label (they would
#' turn the pages into sub-figures).
#'
#' @param pages A list of pages from `.assemblePages()` (or any list of plots).
#' @param pageBreak Markup written between pages. The default is the Quarto
#'   page-break shortcode.
#'
#' @return `pages`, invisibly.
#' @noRd
.printPages <- function(pages, pageBreak = "{{< pagebreak >}}") {
	if (inherits(pages, "ggplot")) pages <- list(pages)
	for (k in seq_along(pages)) {
		print(pages[[k]])
		if (k < length(pages)) cat("\n\n", pageBreak, "\n\n", sep = "")
	}
	invisible(pages)
}

#' Text area of a Word reference document
#'
#' Width and height of the text area (page size minus margins) of a `.docx`
#' file, e.g. the `reference-doc` of a Quarto report. Use it as the basis of the
#' figure sizes: a figure wider than the text area is shrunk by Word, together
#' with its fonts.
#'
#' Requires the officer package. In a report, load monolixSuiteTFL before
#' officer (officer loads zip, which must be loaded after lixoftConnectors is
#' initialized).
#'
#' @param referenceDocx Path to the `.docx` file.
#'
#' @return A named numeric vector `c(width = , height = )` in inches.
#' @noRd
.getDocxTextArea <- function(referenceDocx) {
	if (!requireNamespace("officer", quietly = TRUE))
		stop(".getDocxTextArea() requires the officer package.", call. = FALSE)
	if (!is.character(referenceDocx) || length(referenceDocx) != 1 || !file.exists(referenceDocx))
		stop("Reference document not found: ", referenceDocx, call. = FALSE)
	d <- officer::docx_dim(officer::read_docx(referenceDocx))
	c(width  = unname(d$page["width"]  - d$margins["left"] - d$margins["right"]),
		height = unname(d$page["height"] - d$margins["top"]  - d$margins["bottom"]))
}
