# Rendering Quarto reports to Word.
#
# Quarto and pandoc produce two defects in .docx output that matter for reports
# built with this package; renderReport() renders and repairs them in one step.
#
# 1. Corrupt tables. Quarto wraps a cross-referenced table (`label: tbl-...`
#    with `tbl-cap`) in a one-cell layout table that holds the caption and the
#    table. When the table is a flextable -- every styleTFL() table is -- that
#    cell ends with the flextable instead of a paragraph. Word requires every
#    table cell to end with a paragraph, so it reports the whole file as
#    corrupted ("Word found unreadable content") and offers a repair that drops
#    the comments' reply and resolve support. flextable::repair_docx() does not
#    fix it. .docxCloseTableCells() closes each such cell with an empty
#    paragraph.
# 2. Classic comments. Pandoc writes Word comments in the classic format only
#    (word/comments.xml), which Word shows as "Commented [n]" balloons that
#    cannot be replied to or resolved. Word shows threaded, modern comments
#    when the file also has what Word itself writes: paragraph ids
#    (w14:paraId) on body and comment paragraphs, document ids in settings.xml,
#    and the commentsExtended, commentsIds, commentsExtensible and people
#    parts. .docxModernComments() adds them.
#
# Both repairs change no content, and both are idempotent: a second run finds
# nothing to change.
#
# The repairs work on the XML text rather than through an XML parser: they
# insert elements and attributes at known places and leave every other byte of
# pandoc's output untouched.

#' Render a Quarto report and repair its Word output
#'
#' Internal: not exported, call it as `monolixSuiteTFL:::renderReport()`.
#'
#' Renders `input` with [quarto::quarto_render()], then post-processes every
#' Word file the render wrote so that Word opens it without a repair prompt and
#' shows its comments as modern comments that can be replied to and resolved.
#' The post-processing changes no content:
#'
#' * **Tables.** Quarto places a cross-referenced table (a chunk with
#'   `label: tbl-...` and `tbl-cap`) in a layout table together with its
#'   caption. When the table is a flextable, as every [styleTFL()] table is, the
#'   layout cell ends with the flextable, which Word reports as unreadable
#'   content. Each such cell is closed with an empty paragraph.
#' * **Comments.** Pandoc writes comments in the classic Word format only. When
#'   the document has comments and `modernComments = TRUE`, the paragraph ids,
#'   document ids and comment parts Word needs for modern comments are added.
#'
#' The repairs do not depend on the reference document (`reference-doc`) or
#' template, so a report rendered with the user's own reference document is
#' repaired the same way.
#'
#' Only Word files written by this render are changed: files that are new or
#' modified after the render, in the folders Quarto writes to -- the folder of
#' `input`, the working directory (for `output_file`), the folder given with
#' `--output-dir` in `quarto_args`, and the `output-dir` of the Quarto project
#' `input` belongs to. PDF and HTML outputs are left as they are. If the render
#' targets Word but no Word file it wrote is found, `renderReport()` warns
#' rather than returning silently. Rendering an already repaired file again is
#' harmless; the counts are then 0.
#'
#' The `.qmd` runs in its own R process, so `renderReport()` can be called from a
#' session that has lixoftConnectors initialized. The post-processing loads the
#' `zip` package into the calling session after the render; on Windows,
#' lixoftConnectors can no longer be initialized in a session where `zip` is
#' loaded, so initialize it before calling `renderReport()` if the same session
#' needs it later.
#'
#' @param input Path to the `.qmd` file. A folder (a whole Quarto project) is
#'   not accepted.
#' @param ... Further arguments to [quarto::quarto_render()], for example
#'   `output_format`, `execute_params` or `quarto_args`. `as_job` is not
#'   accepted: the render always runs in the foreground, so that the output
#'   exists when it is post-processed.
#' @param modernComments If `TRUE` (default), upgrade the comments of Word
#'   outputs to modern comments. If `FALSE`, only the tables are repaired.
#' @return Invisibly, a data frame with one row per Word file post-processed:
#'   `file`, `cellsClosed` (layout cells closed with a paragraph),
#'   `paragraphIds` (body paragraphs given an id) and `comments` (comments
#'   upgraded).
#' @examples
#' \dontrun{
#' monolixSuiteTFL:::renderReport("Reporting/report.qmd")
#' monolixSuiteTFL:::renderReport("Reporting/report.qmd", execute_params = list(final = TRUE))
#' }
#' @keywords internal
renderReport <- function(input, ..., modernComments = TRUE) {
	if (!is.character(input) || length(input) != 1 || is.na(input) || !file.exists(input) ||
			dir.exists(input)) {
		stop("'input' must be the path to an existing .qmd file, not a folder.", call. = FALSE)
	}
	if (!is.logical(modernComments) || length(modernComments) != 1 || is.na(modernComments)) {
		stop("'modernComments' must be TRUE or FALSE.", call. = FALSE)
	}
	dots <- list(...)
	if ("as_job" %in% names(dots)) {
		stop("renderReport() always renders in the foreground; do not pass 'as_job'.", call. = FALSE)
	}
	if (!requireNamespace("quarto", quietly = TRUE)) {
		stop("The quarto package is necessary for renderReport(). Please install it from CRAN.",
				 call. = FALSE)
	}
	# checked without loading: zip is loaded only after the render (see the docs)
	if (!nzchar(system.file(package = "zip"))) {
		stop("The zip package is necessary for renderReport(). Please install it from CRAN.",
				 call. = FALSE)
	}

	inspect <- .quartoInspect(input, dots$profile)
	dirs <- .renderOutputDirs(input, dots$quarto_args, !is.null(dots$output_file),
														.projectOutputDir(inspect, input))
	before <- .docxSnapshot(dirs)
	quarto::quarto_render(input, ..., as_job = FALSE)
	after <- .docxSnapshot(dirs)
	written <- names(after)[is.na(before[names(after)]) | before[names(after)] != after]

	rows <- lapply(written, function(f) {
		res <- .postprocessDocx(f, modernComments = modernComments)
		data.frame(file = f, cellsClosed = res$cellsClosed, paragraphIds = res$paragraphIds,
							 comments = res$comments, stringsAsFactors = FALSE)
	})
	out <- if (length(rows)) do.call(rbind, rows) else
		data.frame(file = character(0), cellsClosed = integer(0), paragraphIds = integer(0),
							 comments = integer(0), stringsAsFactors = FALSE)
	if (!nrow(out) && .rendersWord(inspect, dots$output_format)) {
		warning("renderReport() found no Word file written by this render, so none was repaired. ",
						"It looked in: ", paste(dirs, collapse = ", "), ".", call. = FALSE)
	}
	invisible(out)
}

#' `quarto::quarto_inspect()` of `input`, or `NULL` if it fails
#' @noRd
.quartoInspect <- function(input, profile = NULL) {
	tryCatch(quarto::quarto_inspect(input, profile = profile, quiet = TRUE),
					 error = function(e) NULL)
}

#' Output folder of the Quarto project `input` belongs to
#'
#' Quarto writes a project file to `<project>/<output-dir>/<subfolder of the
#' input within the project>`.
#' @param inspect Result of `.quartoInspect()` for `input`.
#' @param input The document being rendered (the project may have others).
#' @return The folder, or `NULL` when `input` is not in a project with an
#'   `output-dir`.
#' @noRd
.projectOutputDir <- function(inspect, input) {
	project <- inspect$project
	od <- project$config$project[["output-dir"]]
	if (is.null(project$dir) || is.null(od) || !nzchar(od)) return(NULL)
	projectDir <- normalizePath(project$dir, winslash = "/", mustWork = FALSE)
	inputDir <- dirname(normalizePath(input, winslash = "/", mustWork = FALSE))
	sub <- if (startsWith(inputDir, paste0(projectDir, "/"))) substring(inputDir, nchar(projectDir) + 2) else ""
	normalizePath(file.path(.resolvePath(od, projectDir), sub), winslash = "/", mustWork = FALSE)
}

#' Whether a render targets Word
#'
#' From `output_format` when given (other than "all"), else from the formats
#' Quarto reports for the document. `FALSE` when neither is known.
#' @noRd
.rendersWord <- function(inspect, output_format = NULL) {
	if (!is.null(output_format) && !identical(output_format, "all")) {
		return(any(grepl("docx", output_format, fixed = TRUE)))
	}
	any(vapply(inspect$formats, function(f) identical(f$pandoc$to, "docx"), logical(1)))
}

#' `path` resolved against `base` unless it is absolute
#' @noRd
.resolvePath <- function(path, base) {
	if (grepl("^(/|\\\\|[A-Za-z]:|~)", path)) path.expand(path) else file.path(base, path)
}

#' Folders a render of `input` writes its outputs to
#'
#' The folder of `input`; the working directory when `output_file` is given
#' (Quarto writes it there, and accepts only a file name, no path); the folder
#' given with `--output-dir X` or `--output-dir=X` in `quarto_args` (relative to
#' the folder of `input`); and the project output folder.
#' @noRd
.renderOutputDirs <- function(input, quarto_args = NULL, outputFile = FALSE, projectOutputDir = NULL) {
	base <- dirname(normalizePath(input, winslash = "/", mustWork = TRUE))
	dirs <- base
	if (outputFile) dirs <- c(dirs, getwd())
	args <- as.character(quarto_args)
	i <- which(args == "--output-dir")
	od <- c(args[i[i < length(args)] + 1], sub("^--output-dir=", "", grep("^--output-dir=", args, value = TRUE)))
	dirs <- c(dirs, vapply(od, .resolvePath, character(1), base = base, USE.NAMES = FALSE), projectOutputDir)
	unique(normalizePath(dirs, winslash = "/", mustWork = FALSE))
}

#' Modification time and size of the .docx files in `dirs`
#'
#' @return A named character vector (path -> "mtime|size"); Word lock files
#'   (`~$...`) are ignored.
#' @noRd
.docxSnapshot <- function(dirs) {
	files <- unlist(lapply(dirs[dir.exists(dirs)], list.files, pattern = "\\.docx$",
												 full.names = TRUE, ignore.case = TRUE))
	files <- files[!startsWith(basename(files), "~$")]
	if (!length(files)) return(stats::setNames(character(0), character(0)))
	files <- normalizePath(files, winslash = "/")
	info <- file.info(files)
	# sprintf formats each time on its own; format() would pad them to a common width, so
	# a file's entry would change when the render adds another file
	stats::setNames(sprintf("%.6f|%.0f", as.numeric(info$mtime), info$size), files)
}

#' Repair a rendered .docx in place
#'
#' Closes layout table cells that end with a table, and (if `modernComments`)
#' upgrades classic comments to modern comments. See the top of this file.
#' @return A list with the counts `cellsClosed`, `paragraphIds` and `comments`.
#' @noRd
.postprocessDocx <- function(docx, out = docx, modernComments = TRUE) {
	stopifnot(file.exists(docx))
	if (!requireNamespace("zip", quietly = TRUE)) {
		stop("The zip package is necessary to post-process Word files. Please install it from CRAN.",
				 call. = FALSE)
	}
	tmp <- tempfile("docx_")
	dir.create(tmp)
	on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
	utils::unzip(docx, exdir = tmp)
	part <- function(p) file.path(tmp, p)
	has <- function(p) file.exists(part(p))
	rd <- function(p) .readXmlPart(part(p))
	wr <- function(p, x) writeBin(charToRaw(enc2utf8(x)), part(p))

	res <- list(cellsClosed = 0L, paragraphIds = 0L, comments = 0L)
	doc <- rd("word/document.xml")
	closed <- .docxCloseTableCells(doc)
	doc <- closed$xml
	res$cellsClosed <- closed$n

	modernParts <- c("word/commentsExtended.xml", "word/commentsIds.xml", "word/commentsExtensible.xml")
	if (modernComments && has("word/comments.xml") && !any(has(modernParts))) {
		mc <- .docxModernComments(doc = doc, comments = rd("word/comments.xml"),
															settings = if (has("word/settings.xml")) rd("word/settings.xml"),
															contentTypes = rd("[Content_Types].xml"),
															rels = rd("word/_rels/document.xml.rels"))
		if (mc$comments > 0) {
			doc <- mc$doc
			wr("word/comments.xml", mc$commentsXml)
			if (!is.null(mc$settings)) wr("word/settings.xml", mc$settings)
			wr("[Content_Types].xml", mc$contentTypes)
			wr("word/_rels/document.xml.rels", mc$rels)
			for (p in names(mc$newParts)) wr(p, mc$newParts[[p]])
			res$paragraphIds <- mc$paragraphIds
			res$comments <- mc$comments
		}
	}
	if (res$cellsClosed == 0L && res$comments == 0L) {
		if (!identical(normalizePath(out, mustWork = FALSE), normalizePath(docx))) {
			if (!file.copy(docx, out, overwrite = TRUE)) stop("Could not write ", out, call. = FALSE)
		}
		return(res)
	}
	wr("word/document.xml", doc)

	files <- list.files(tmp, recursive = TRUE, all.files = TRUE, no.. = TRUE)
	files <- c("[Content_Types].xml", setdiff(files, "[Content_Types].xml"))
	zf <- tempfile(fileext = ".docx")
	on.exit(unlink(zf), add = TRUE)
	zip::zip(zf, files = files, root = tmp, mode = "mirror")
	if (!file.copy(zf, out, overwrite = TRUE)) stop("Could not write ", out, call. = FALSE)
	res
}

#' Read an XML part of an unzipped .docx as one UTF-8 string
#' @noRd
.readXmlPart <- function(path) {
	x <- rawToChar(readBin(path, "raw", file.info(path)$size))
	Encoding(x) <- "UTF-8"
	x
}

#' Close every table cell that ends with a table
#'
#' Word requires a table cell to end with a paragraph. Bookmark ends between
#' the nested table and the end of the cell are kept where they are.
#' @param doc The text of word/document.xml.
#' @return A list: `xml` (the repaired text) and `n` (cells closed).
#' @noRd
.docxCloseTableCells <- function(doc) {
	pat <- "(</w:tbl>)((?:\\s*<w:bookmarkEnd [^>]*/>)*)(\\s*</w:tc>)"
	m <- gregexpr(pat, doc, perl = TRUE)[[1]]
	n <- sum(m > 0)
	if (n == 0L) return(list(xml = doc, n = 0L))
	list(xml = gsub(pat, "\\1\\2<w:p></w:p>\\3", doc, perl = TRUE), n = as.integer(n))
}

.docxNamespaces <- c(
	w14 = "http://schemas.microsoft.com/office/word/2010/wordml",
	w15 = "http://schemas.microsoft.com/office/word/2012/wordml",
	mc  = "http://schemas.openxmlformats.org/markup-compatibility/2006")

#' Declare namespaces and mc:Ignorable prefixes on the root element of a part
#'
#' @param x Text of the part.
#' @param root Qualified name of the root element, e.g. "w:document".
#' @param prefixes Prefixes of `.docxNamespaces` to declare if missing.
#' @param ignorable Prefixes to add to mc:Ignorable.
#' @noRd
.xmlDeclareNamespaces <- function(x, root, prefixes, ignorable) {
	m <- regmatches(x, regexpr(paste0("<", root, "\\b[^>]*>"), x, perl = TRUE))
	if (!length(m)) return(x)
	selfClosing <- endsWith(m, "/>")
	tag <- sub("/?>$", "", m)
	for (p in prefixes) {
		if (!grepl(paste0("xmlns:", p, "="), tag, fixed = TRUE)) {
			tag <- paste0(tag, " xmlns:", p, "=\"", .docxNamespaces[[p]], "\"")
		}
	}
	if (!grepl("mc:Ignorable=", tag, fixed = TRUE)) {
		tag <- paste0(tag, " mc:Ignorable=\"", paste(ignorable, collapse = " "), "\"")
	} else {
		cur <- sub('.*mc:Ignorable="([^"]*)".*', "\\1", tag)
		add <- setdiff(ignorable, strsplit(cur, " ")[[1]])
		if (length(add)) {
			tag <- sub('mc:Ignorable="([^"]*)"',
								 paste0('mc:Ignorable="\\1 ', paste(add, collapse = " "), '"'), tag)
		}
	}
	sub(m, paste0(tag, if (selfClosing) "/>" else ">"), x, fixed = TRUE)
}

#' Generator of unused 8-digit hex ids for w14:paraId and friends
#'
#' Word requires paraId < 0x80000000. Ids are sequential, so the session's
#' random-number stream is not touched.
#' @param used Ids already present in the document.
#' @return A function of `n` that returns `n` new ids.
#' @noRd
.docxIdGenerator <- function(used = character(0)) {
	nextId <- 0x10000000
	# ids are handed out in increasing order, so only the ids already in the
	# document can collide; candidates are drawn in batches (linear time)
	function(n) {
		out <- character(0)
		while (length(out) < n) {
			need <- n - length(out)
			cand <- sprintf("%08X", nextId + seq_len(need))
			nextId <<- nextId + need
			out <- c(out, cand[!cand %in% used])
		}
		out
	}
}

#' Decode the XML character references and predefined entities in `x`
#' @noRd
.xmlUnescape <- function(x) {
	m <- gregexpr("&#(x[0-9A-Fa-f]+|[0-9]+);", x, perl = TRUE)
	regmatches(x, m) <- lapply(regmatches(x, m), function(refs) {
		code <- sub("^&#(.*);$", "\\1", refs)
		hex <- startsWith(code, "x")
		num <- ifelse(hex, strtoi(substring(code, 2), 16L), strtoi(code, 10L))
		vapply(num, intToUtf8, character(1))
	})
	for (e in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&apos;", "'"), c("&amp;", "&"))) {
		x <- gsub(e[1], e[2], x, fixed = TRUE)
	}
	x
}

#' Escape `x` for use in an XML attribute value
#' @noRd
.xmlEscapeAttr <- function(x) {
	x <- gsub("&", "&amp;", x, fixed = TRUE)
	x <- gsub("<", "&lt;", x, fixed = TRUE)
	x <- gsub(">", "&gt;", x, fixed = TRUE)
	gsub("\"", "&quot;", x, fixed = TRUE)
}

#' Initials for a comment author, as an escaped attribute value
#'
#' The first letter or digit of each word of the author's name; words without
#' one ("&", "-") are skipped.
#' @param author The `w:author` attribute value, still XML-escaped.
#' @noRd
.commentInitials <- function(author) {
	words <- strsplit(trimws(.xmlUnescape(author)), "\\s+")[[1]]
	first <- vapply(words, function(w) {
		m <- regmatches(w, regexpr("[[:alnum:]]", w))
		if (length(m)) m else ""
	}, character(1), USE.NAMES = FALSE)
	.xmlEscapeAttr(toupper(paste(first, collapse = "")))
}

#' Upgrade classic Word comments to modern comments
#'
#' Adds paragraph ids to body paragraphs and to the last paragraph of each
#' comment, initials to comments that have none, document ids to settings.xml,
#' and the commentsExtended, commentsIds, commentsExtensible and people parts
#' with their content types and relationships.
#'
#' @param doc,comments,settings,contentTypes,rels Text of word/document.xml,
#'   word/comments.xml, word/settings.xml (or `NULL`), [Content_Types].xml and
#'   word/_rels/document.xml.rels.
#' @return A list with the updated `doc`, `commentsXml`, `settings`,
#'   `contentTypes` and `rels`, `newParts` (named by path in the package), and
#'   the counts `paragraphIds` and `comments`. With no comments, or comments
#'   that already carry paragraph ids (written by Word, not pandoc),
#'   `comments` is 0 and nothing is changed.
#' @noRd
.docxModernComments <- function(doc, comments, settings, contentTypes, rels) {
	cm <- comments
	blocksMatch <- gregexpr("(?s)<w:comment\\b.*?</w:comment>", cm, perl = TRUE)
	blocks <- regmatches(cm, blocksMatch)[[1]]
	if (!length(blocks) || grepl("w14:paraId=", cm, fixed = TRUE)) {
		return(list(doc = doc, commentsXml = cm, settings = settings, contentTypes = contentTypes,
								rels = rels, newParts = list(), paragraphIds = 0L, comments = 0L))
	}
	idRe <- '(?<=w14:paraId=")[0-9A-Fa-f]{8}'
	used <- toupper(unique(c(regmatches(doc, gregexpr(idRe, doc, perl = TRUE))[[1]],
													 regmatches(cm, gregexpr(idRe, cm, perl = TRUE))[[1]])))
	newIds <- .docxIdGenerator(used)
	ns <- .docxNamespaces

	# body paragraphs
	doc <- .xmlDeclareNamespaces(doc, "w:document", c("w14", "mc"), "w14")
	pm <- gregexpr("<w:p(?=[ >])(?![^>]*w14:paraId)", doc, perl = TRUE)
	k <- sum(pm[[1]] > 0)
	if (k > 0) {
		regmatches(doc, pm) <- list(sprintf('<w:p w14:paraId="%s" w14:textId="%s"', newIds(k), newIds(k)))
	}

	# comments: paraId on each comment's last paragraph, initials, author and date
	cm <- .xmlDeclareNamespaces(cm, "w:comments", c("w14", "mc"), "w14")
	blocksMatch <- gregexpr("(?s)<w:comment\\b.*?</w:comment>", cm, perl = TRUE)
	blocks <- regmatches(cm, blocksMatch)[[1]]
	pid <- newIds(length(blocks))
	dur <- newIds(length(blocks))
	authors <- character(length(blocks))
	dates <- character(length(blocks))
	for (i in seq_along(blocks)) {
		b <- blocks[[i]]
		a <- sub('(?s)^<w:comment [^>]*w:author="([^"]*)".*', "\\1", b, perl = TRUE)
		if (identical(a, b)) a <- ""
		d <- sub('(?s)^<w:comment [^>]*w:date="([^"]*)".*', "\\1", b, perl = TRUE)
		authors[i] <- a
		dates[i] <- if (identical(d, b)) "2000-01-01T00:00:00Z" else d
		if (!grepl("^<w:comment [^>]*w:initials=", b, perl = TRUE)) {
			b <- sub("^<w:comment ", paste0('<w:comment w:initials="', .commentInitials(a), '" '), b)
		}
		p <- gregexpr("<w:p(?=[ >])", b, perl = TRUE)[[1]]
		if (p[1] > 0) {
			last <- p[length(p)]
			b <- paste0(substr(b, 1, last + 3), ' w14:paraId="', pid[i], '" w14:textId="77777777"',
									substr(b, last + 4, nchar(b)))
		}
		blocks[[i]] <- b
	}
	regmatches(cm, blocksMatch) <- list(blocks)

	hdr <- '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>\n'
	people <- unique(authors)
	newParts <- list(
		"word/commentsExtended.xml" = paste0(
			hdr, '<w15:commentsEx xmlns:mc="', ns[["mc"]], '" xmlns:w15="', ns[["w15"]], '" mc:Ignorable="w15">',
			paste0('<w15:commentEx w15:paraId="', pid, '" w15:done="0"/>', collapse = ""),
			'</w15:commentsEx>'),
		"word/commentsIds.xml" = paste0(
			hdr, '<w16cid:commentsIds xmlns:mc="', ns[["mc"]],
			'" xmlns:w16cid="http://schemas.microsoft.com/office/word/2016/wordml/cid" mc:Ignorable="w16cid">',
			paste0('<w16cid:commentId w16cid:paraId="', pid, '" w16cid:durableId="', dur, '"/>', collapse = ""),
			'</w16cid:commentsIds>'),
		"word/commentsExtensible.xml" = paste0(
			hdr, '<w16cex:commentsExtensible xmlns:mc="', ns[["mc"]],
			'" xmlns:w16cex="http://schemas.microsoft.com/office/word/2018/wordml/cex" mc:Ignorable="w16cex">',
			paste0('<w16cex:commentExtensible w16cex:durableId="', dur, '" w16cex:dateUtc="', dates, '"/>',
						 collapse = ""),
			'</w16cex:commentsExtensible>'),
		"word/people.xml" = paste0(
			hdr, '<w15:people xmlns:mc="', ns[["mc"]], '" xmlns:w15="', ns[["w15"]], '" mc:Ignorable="w15">',
			paste0('<w15:person w15:author="', people, '"><w15:presenceInfo w15:providerId="None" w15:userId="',
						 people, '"/></w15:person>', collapse = ""),
			'</w15:people>'))

	# document ids in settings
	# (each only if missing: a reference document saved by Word 2010 has w14:docId but no w15:docId)
	if (!is.null(settings)) {
		add <- character(0)
		if (!grepl("<w14:docId\\b", settings, perl = TRUE)) {
			add <- c(add, paste0('<w14:docId w14:val="', newIds(1), '"/>'))
		}
		if (!grepl("<w15:docId\\b", settings, perl = TRUE)) {
			h <- newIds(4)                                         # 4 x 8 hex digits -> one GUID
			guid <- paste0(h[1], "-", substr(h[2], 1, 4), "-", substr(h[2], 5, 8), "-",
										 substr(h[3], 1, 4), "-", substr(h[3], 5, 8), h[4])
			add <- c(add, paste0('<w15:docId w15:val="{', guid, '}"/>'))
		}
		if (length(add)) {
			settings <- .xmlDeclareNamespaces(settings, "w:settings", c("w14", "w15", "mc"), c("w14", "w15"))
			settings <- sub("</w:settings>", paste0(paste(add, collapse = ""), "</w:settings>"), settings, fixed = TRUE)
		}
	}

	# content types and relationships for the new parts
	relTypes <- c(
		commentsExtended   = "http://schemas.microsoft.com/office/2011/relationships/commentsExtended",
		commentsIds        = "http://schemas.microsoft.com/office/2016/09/relationships/commentsIds",
		commentsExtensible = "http://schemas.microsoft.com/office/2018/08/relationships/commentsExtensible",
		people             = "http://schemas.microsoft.com/office/2011/relationships/people")
	ids <- regmatches(rels, gregexpr('(?<=Id=")rId\\d+', rels, perl = TRUE))[[1]]
	n <- max(c(0, as.integer(sub("rId", "", ids))))
	for (p in names(relTypes)) {
		if (!grepl(paste0("/word/", p, ".xml"), contentTypes, fixed = TRUE)) {
			contentTypes <- sub("</Types>", paste0(
				'<Override PartName="/word/', p, '.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.',
				p, '+xml"/></Types>'), contentTypes, fixed = TRUE)
		}
		if (!grepl(paste0('Target="', p, '.xml"'), rels, fixed = TRUE)) {
			n <- n + 1
			rels <- sub("</Relationships>", paste0('<Relationship Id="rId', n, '" Type="', relTypes[[p]],
																						 '" Target="', p, '.xml"/></Relationships>'), rels, fixed = TRUE)
		}
	}

	list(doc = doc, commentsXml = cm, settings = settings, contentTypes = contentTypes, rels = rels,
			 newParts = newParts, paragraphIds = as.integer(k), comments = length(blocks))
}
