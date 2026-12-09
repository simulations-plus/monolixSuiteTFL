# Tests for R/RenderReport.R. The string helpers are tested on synthetic XML;
# the end-to-end tests render tests/testthat/fixtures/render-report/report.qmd
# with Quarto and are skipped when Quarto or the packages it needs are missing.

corruptCell <- "</w:tbl>(\\s*<w:bookmarkEnd [^>]*/>)*\\s*</w:tc>"

# Text of one part of a .docx
docxPart <- function(docx, part) {
	tmp <- withr::local_tempdir()
	utils::unzip(docx, files = part, exdir = tmp)
	path <- file.path(tmp, part)
	if (!file.exists(path)) return(NULL)
	.readXmlPart(path)
}

docxParts <- function(docx) utils::unzip(docx, list = TRUE)$Name

# --- .docxCloseTableCells ------------------------------------------------------

test_that(".docxCloseTableCells closes cells that end with a table, keeping bookmark ends", {
	doc <- paste0(
		"<w:tbl><w:tr><w:tc><w:p>caption</w:p><w:tbl><w:tr/></w:tbl><w:bookmarkEnd w:id=\"20\" /></w:tc></w:tr></w:tbl>",
		"<w:tbl><w:tr><w:tc><w:tbl><w:tr/></w:tbl>\n  </w:tc></w:tr></w:tbl>",
		"<w:tbl><w:tr><w:tc><w:p>ordinary cell</w:p></w:tc></w:tr></w:tbl>")
	res <- .docxCloseTableCells(doc)
	expect_equal(res$n, 2L)
	expect_false(grepl(corruptCell, res$xml, perl = TRUE))
	expect_match(res$xml, "</w:tbl><w:bookmarkEnd w:id=\"20\" /><w:p></w:p></w:tc>", fixed = TRUE)
	expect_match(res$xml, "<w:p>ordinary cell</w:p></w:tc>", fixed = TRUE)

	again <- .docxCloseTableCells(res$xml)                 # idempotent
	expect_equal(again$n, 0L)
	expect_identical(again$xml, res$xml)
})

# --- .xmlDeclareNamespaces -----------------------------------------------------

test_that(".xmlDeclareNamespaces adds missing namespaces once and extends mc:Ignorable", {
	x <- '<?xml version="1.0"?><w:document xmlns:w="W"><w:body/></w:document>'
	y <- .xmlDeclareNamespaces(x, "w:document", c("w14", "mc"), "w14")
	expect_match(y, 'xmlns:w14="http://schemas.microsoft.com/office/word/2010/wordml"', fixed = TRUE)
	expect_match(y, 'mc:Ignorable="w14"', fixed = TRUE)
	expect_identical(.xmlDeclareNamespaces(y, "w:document", c("w14", "mc"), "w14"), y)

	z <- .xmlDeclareNamespaces(y, "w:document", c("w15"), c("w14", "w15"))
	expect_match(z, 'mc:Ignorable="w14 w15"', fixed = TRUE)
	expect_equal(lengths(regmatches(z, gregexpr("xmlns:w14=", z, fixed = TRUE))), 1L)

	expect_identical(.xmlDeclareNamespaces("<other/>", "w:document", "w14", "w14"), "<other/>")
})

# --- .docxIdGenerator ----------------------------------------------------------

test_that(".docxIdGenerator returns unique 8-digit ids below 0x80000000, skipping used ones", {
	gen <- .docxIdGenerator(used = c("10000001", "10000003"))
	ids <- c(gen(3), gen(2))
	expect_equal(ids, c("10000002", "10000004", "10000005", "10000006", "10000007"))
	expect_true(all(strtoi(ids, 16L) < 0x80000000))
	expect_length(gen(0), 0)
})

test_that(".docxIdGenerator takes linear time for many ids", {
	used <- sprintf("%08X", 0x10000000 + seq(1, 1e5, by = 2))  # every other id already taken
	gen <- .docxIdGenerator(used)
	elapsed <- system.time(ids <- c(gen(5e4), gen(5e4)))[["elapsed"]]
	expect_lt(elapsed, 5)
	expect_length(ids, 1e5)
	expect_equal(anyDuplicated(ids), 0L)
	expect_false(any(ids %in% used))
})

# --- comment initials ----------------------------------------------------------

test_that(".commentInitials decodes the escaped author and escapes the initials", {
	expect_equal(.commentInitials("Monolix Agent"), "MA")
	expect_equal(.commentInitials("Smith &amp; Jones"), "SJ")         # "&" is not a word with a letter
	expect_equal(.commentInitials("&#xC9;mile &#90;ola"), "ÉZ")  # character references
	expect_equal(.commentInitials("O&apos;Brien - Lee"), "OL")
	expect_equal(.commentInitials(""), "")
	expect_equal(.xmlEscapeAttr("a&b<\"c\">"), "a&amp;b&lt;&quot;c&quot;&gt;")
	expect_equal(.xmlUnescape("&lt;&amp;lt;&gt;"), "<&lt;>")        # &amp; decoded last
})

# --- .docxModernComments -------------------------------------------------------

syntheticParts <- function(nComments = 2) {
	comment <- function(i, author) sprintf(
		'<w:comment w:id="%d" w:author="%s" w:date="2026-01-0%dT00:00:00Z"><w:p><w:r><w:t>c%d</w:t></w:r></w:p><w:p><w:r><w:t>end</w:t></w:r></w:p></w:comment>',
		i, author, i, i)
	authors <- c("Monolix Agent", "Jane Q Reviewer", "Smith &amp; Jones", "Monolix Agent")
	list(
		doc = '<w:document xmlns:w="W"><w:body><w:p><w:r/></w:p><w:p w14:paraId="10000001"><w:pPr/></w:p><w:p/></w:body></w:document>',
		comments = paste0('<w:comments xmlns:w="W">',
											paste(vapply(seq_len(nComments), function(i) comment(i, authors[i]), ""), collapse = ""),
											'</w:comments>'),
		settings = '<w:settings xmlns:w="W"><w:zoom/></w:settings>',
		contentTypes = '<Types><Default Extension="xml"/></Types>',
		rels = '<Relationships><Relationship Id="rId1" Target="styles.xml"/><Relationship Id="rId7" Target="comments.xml"/></Relationships>')
}

test_that(".docxModernComments upgrades every comment and adds the modern-comment parts", {
	p <- syntheticParts(4)
	res <- do.call(.docxModernComments, p)

	expect_equal(res$comments, 4L)
	expect_equal(res$paragraphIds, 1L)                     # <w:p> without id; <w:p/> and the one with an id are left
	expect_match(res$doc, '<w:p w14:paraId="[0-9A-F]{8}" w14:textId="[0-9A-F]{8}"><w:r/>', perl = TRUE)
	expect_match(res$doc, 'mc:Ignorable="w14"', fixed = TRUE)

	# the paraId goes on the last paragraph of each comment, and is listed in the new parts
	pids <- regmatches(res$commentsXml, gregexpr('(?<=w14:paraId=")[0-9A-F]{8}', res$commentsXml, perl = TRUE))[[1]]
	expect_length(pids, 4)
	expect_false("10000001" %in% pids)                     # already used in the body
	expect_match(res$commentsXml, '<w:p w14:paraId="[0-9A-F]{8}" w14:textId="77777777"><w:r><w:t>end', perl = TRUE)
	expect_match(res$commentsXml, 'w:initials="MA"', fixed = TRUE)
	expect_match(res$commentsXml, 'w:initials="JQR"', fixed = TRUE)
	expect_match(res$commentsXml, 'w:initials="SJ"', fixed = TRUE)  # no bare "&" from "Smith &amp; Jones"

	expect_setequal(names(res$newParts), c("word/commentsExtended.xml", "word/commentsIds.xml",
																				 "word/commentsExtensible.xml", "word/people.xml"))
	for (id in pids) expect_match(res$newParts[["word/commentsExtended.xml"]], id, fixed = TRUE)
	expect_match(res$newParts[["word/commentsExtensible.xml"]], 'w16cex:dateUtc="2026-01-02T00:00:00Z"', fixed = TRUE)
	people <- res$newParts[["word/people.xml"]]
	expect_equal(lengths(regmatches(people, gregexpr("<w15:person ", people, fixed = TRUE))), 3L)  # 4 comments, 3 unique authors
	expect_match(people, 'w15:author="Smith &amp; Jones"', fixed = TRUE)  # kept escaped

	expect_match(res$settings, "<w15:docId w15:val=\"\\{[0-9A-F]{8}-[0-9A-F]{4}-[0-9A-F]{4}-[0-9A-F]{4}-[0-9A-F]{12}\\}\"/>", perl = TRUE)
	for (part in c("commentsExtended", "commentsIds", "commentsExtensible", "people")) {
		expect_match(res$contentTypes, paste0('PartName="/word/', part, '.xml"'), fixed = TRUE)
		expect_match(res$rels, paste0('Target="', part, '.xml"'), fixed = TRUE)
	}
	relIds <- regmatches(res$rels, gregexpr('(?<=Id=")rId\\d+', res$rels, perl = TRUE))[[1]]
	expect_equal(anyDuplicated(relIds), 0L)
	expect_true(all(c("rId8", "rId9", "rId10", "rId11") %in% relIds))  # numbered after the highest existing id

	if (requireNamespace("xml2", quietly = TRUE)) {        # every part is well-formed XML
		wrap <- function(x) paste0('<r xmlns:w="W" xmlns:w14="W14" xmlns:mc="MC">', sub("^<\\?xml[^>]*>\\s*", "", x), "</r>")
		for (x in c(res$newParts, list(res$doc, res$commentsXml, res$settings))) {
			expect_silent(xml2::read_xml(if (grepl("^<\\?xml", x)) x else wrap(x)))
		}
	}
})

test_that(".docxModernComments adds only the document ids settings.xml lacks", {
	count <- function(x, tag) lengths(regmatches(x, gregexpr(paste0("<", tag, " "), x, fixed = TRUE)))
	p <- syntheticParts(1)

	p$settings <- '<w:settings xmlns:w="W"><w14:docId w14:val="1"/><w15:docId w15:val="{X}"/></w:settings>'
	expect_identical(do.call(.docxModernComments, p)$settings, p$settings)

	p$settings <- '<w:settings xmlns:w="W"><w14:docId w14:val="1"/></w:settings>'  # Word 2010
	s <- do.call(.docxModernComments, p)$settings
	expect_equal(count(s, "w14:docId"), 1L)
	expect_equal(count(s, "w15:docId"), 1L)

	p$settings <- '<w:settings xmlns:w="W"><w15:docId w15:val="{X}"/></w:settings>'
	s <- do.call(.docxModernComments, p)$settings
	expect_equal(count(s, "w14:docId"), 1L)
	expect_equal(count(s, "w15:docId"), 1L)
})

test_that(".docxModernComments changes nothing without comments, or when comments already have ids", {
	p <- syntheticParts(2)
	p$comments <- sub("<w:p>", '<w:p w14:paraId="0A000001" w14:textId="77777777">', p$comments, fixed = TRUE)
	res <- do.call(.docxModernComments, p)
	expect_equal(res$comments, 0L)
	expect_identical(res$commentsXml, p$comments)
	expect_identical(res$doc, p$doc)
	expect_length(res$newParts, 0)

	p0 <- syntheticParts(0)
	res0 <- do.call(.docxModernComments, p0)
	expect_equal(res0$comments, 0L)
	expect_identical(res0$doc, p0$doc)
	expect_length(res0$newParts, 0)
})

# --- renderReport: arguments ---------------------------------------------------

test_that("renderReport validates its arguments", {
	expect_error(renderReport("does-not-exist.qmd"), "existing .qmd")
	qmd <- withr::local_tempfile(fileext = ".qmd", lines = "---\ntitle: x\n---")
	expect_error(renderReport(qmd, modernComments = NA), "TRUE or FALSE")
	expect_error(renderReport(qmd, as_job = TRUE), "foreground")
	expect_error(renderReport(dirname(qmd)), "not a folder")   # a project folder is not accepted
})

test_that(".renderOutputDirs adds every folder Quarto can write to", {
	d <- withr::local_tempdir()
	qmd <- file.path(d, "r.qmd"); writeLines("", qmd)
	base <- normalizePath(d, winslash = "/")
	expect_equal(.renderOutputDirs(qmd), base)

	# --output-dir in both forms, relative to the input's folder
	expect_equal(.renderOutputDirs(qmd, c("--output-dir", "out")), c(base, file.path(base, "out")))
	expect_equal(.renderOutputDirs(qmd, "--output-dir=out2"), c(base, file.path(base, "out2")))

	# output_file goes to the working directory
	wd <- withr::local_tempdir()
	withr::local_dir(wd)
	expect_equal(.renderOutputDirs(qmd, outputFile = TRUE), c(base, normalizePath(wd, winslash = "/")))

	# the project output folder
	expect_equal(.renderOutputDirs(qmd, projectOutputDir = "C:/p/_output/sub"), c(base, "C:/p/_output/sub"))
})

test_that(".projectOutputDir mirrors the input's subfolder under the project output-dir", {
	# a project with two documents: Quarto lists both, the one rendered decides the subfolder
	inspect <- list(project = list(dir = "C:\\p", config = list(project = list(`output-dir` = "_output")),
																 files = list(input = c("C:\\p\\other.qmd", "C:\\p\\sub\\r.qmd"))))
	expect_equal(.projectOutputDir(inspect, "C:/p/sub/r.qmd"),
							 normalizePath("C:/p/_output/sub", winslash = "/", mustWork = FALSE))
	expect_equal(.projectOutputDir(inspect, "C:/p/other.qmd"),
							 normalizePath("C:/p/_output", winslash = "/", mustWork = FALSE))
	inspect$project$config$project$`output-dir` <- NULL                 # project without output-dir
	expect_null(.projectOutputDir(inspect, "C:/p/sub/r.qmd"))
	expect_null(.projectOutputDir(NULL, "C:/p/sub/r.qmd"))              # not a project / inspect failed
})

test_that(".rendersWord uses output_format, else the document's formats", {
	docx <- list(formats = list(docx = list(pandoc = list(to = "docx"))))
	html <- list(formats = list(html = list(pandoc = list(to = "html"))))
	expect_true(.rendersWord(docx))
	expect_false(.rendersWord(html))
	expect_false(.rendersWord(docx, output_format = "html"))
	expect_true(.rendersWord(html, output_format = "monolixsuite-docx"))
	expect_true(.rendersWord(docx, output_format = "all"))
	expect_false(.rendersWord(NULL))
})

# --- renderReport: end to end with Quarto ---------------------------------------

skipUnlessQuarto <- function() {
	skip_on_cran()
	for (p in c("quarto", "flextable", "zip", "rmarkdown")) skip_if_not_installed(p)
	skip_if(is.null(quarto::quarto_path()), "Quarto CLI not available")
}

# Copy the fixture into a temporary folder; returns the path of the copied .qmd
localFixture <- function(env = parent.frame(), referenceDoc = NULL) {
	d <- withr::local_tempdir(.local_envir = env)
	qmd <- file.path(d, "report.qmd")
	lines <- readLines(test_path("fixtures", "render-report", "report.qmd"))
	if (!is.null(referenceDoc)) {
		file.copy(referenceDoc, file.path(d, "reference.docx"))
		lines[lines == "format: docx"] <- "format:\n  docx:\n    reference-doc: reference.docx"
	}
	writeLines(lines, qmd)
	qmd
}

expectRepairedDocx <- function(docx, comments) {
	doc <- docxPart(docx, "word/document.xml")
	expect_false(grepl(corruptCell, doc, perl = TRUE))
	# the closing paragraph also gets a paragraph id when the comments are upgraded
	expect_match(doc, "</w:tbl>(\\s*<w:bookmarkEnd [^>]*/>)*<w:p( [^>]*)?></w:p>\\s*</w:tc>", perl = TRUE)
	parts <- docxParts(docx)
	expect_equal(parts[1], "[Content_Types].xml")
	if (comments > 0) {
		expect_true(all(c("word/commentsExtended.xml", "word/commentsIds.xml",
											"word/commentsExtensible.xml", "word/people.xml") %in% parts))
		ext <- docxPart(docx, "word/commentsExtended.xml")
		expect_equal(lengths(regmatches(ext, gregexpr("<w15:commentEx ", ext, fixed = TRUE))), comments)
	} else {
		expect_false("word/commentsExtended.xml" %in% parts)
	}
	if (requireNamespace("xml2", quietly = TRUE)) {
		for (p in grep("\\.(xml|rels)$", parts, value = TRUE)) {
			expect_silent(xml2::read_xml(docxPart(docx, p)))
		}
	}
}

test_that("renderReport repairs the tables and upgrades the comments of a draft", {
	skipUnlessQuarto()
	qmd <- localFixture()
	# a Word file the render does not write, which would be changed if it were post-processed
	other <- file.path(dirname(qmd), "other.docx")
	quarto::quarto_render(qmd, quiet = TRUE, as_job = FALSE)
	file.rename(sub("\\.qmd$", ".docx", qmd), other)
	expect_match(docxPart(other, "word/document.xml"), corruptCell, perl = TRUE)
	before <- tools::md5sum(other)

	res <- renderReport(qmd, quiet = TRUE)
	expect_equal(nrow(res), 1L)
	expect_equal(basename(res$file), "report.docx")
	expect_equal(res$cellsClosed, 1L)
	expect_equal(res$comments, 2L)
	expect_gt(res$paragraphIds, 0L)
	expectRepairedDocx(res$file, comments = 2)
	expect_equal(tools::md5sum(other), before)

	again <- .postprocessDocx(res$file)                    # idempotent
	expect_equal(unlist(again), c(cellsClosed = 0L, paragraphIds = 0L, comments = 0L))
})

test_that("renderReport repairs a report rendered with a user's reference document", {
	skipUnlessQuarto()
	skip_if_not_installed("officer")
	ref <- withr::local_tempfile(fileext = ".docx")
	print(officer::read_docx(), target = ref)              # a reference doc that is not pandoc's
	qmd <- localFixture(referenceDoc = ref)

	res <- renderReport(qmd, quiet = TRUE)
	expect_equal(res$cellsClosed, 1L)
	expect_equal(res$comments, 2L)
	expectRepairedDocx(res$file, comments = 2)
})

test_that("renderReport repairs the tables of a render without comments, and can skip the comments", {
	skipUnlessQuarto()
	qmd <- localFixture()
	res <- renderReport(qmd, execute_params = list(comment = FALSE), quiet = TRUE)
	expect_equal(res$cellsClosed, 1L)
	expect_equal(res$comments, 0L)
	expect_equal(res$paragraphIds, 0L)
	expectRepairedDocx(res$file, comments = 0)

	res2 <- renderReport(qmd, modernComments = FALSE, quiet = TRUE)
	expect_equal(res2$cellsClosed, 1L)
	expect_equal(res2$comments, 0L)
	expectRepairedDocx(res2$file, comments = 0)
})

test_that("renderReport repairs an output_file, wherever Quarto writes it", {
	skipUnlessQuarto()
	qmd <- localFixture()
	wd <- withr::local_tempdir()
	withr::local_dir(wd)
	res <- renderReport(qmd, output_file = "named.docx", quiet = TRUE)
	expect_equal(nrow(res), 1L)
	# Depending on the Quarto version, output_file goes to the working directory or
	# next to the input (e.g. Quarto 1.6.42); renderReport() searches both. Folders
	# are normalized while they exist, so short (8.3) and long Windows paths match.
	folders <- normalizePath(c(wd, dirname(qmd)), winslash = "/")
	expect_true(file.exists(res$file))
	expect_true(normalizePath(dirname(res$file), winslash = "/") %in% folders)
	expect_equal(basename(res$file), "named.docx")
	expect_equal(res$cellsClosed, 1L)
	expectRepairedDocx(res$file, comments = 2)
})

test_that("renderReport repairs a report in a Quarto project with an output-dir", {
	skipUnlessQuarto()
	proj <- withr::local_tempdir()
	writeLines(c("project:", "  type: default", "  output-dir: _output"), file.path(proj, "_quarto.yml"))
	dir.create(file.path(proj, "sub"))
	qmd <- file.path(proj, "sub", "report.qmd")
	file.copy(test_path("fixtures", "render-report", "report.qmd"), qmd)
	writeLines(c("---", "title: other", "format: html", "---", "", "Another document."),
						 file.path(proj, "other.qmd"))                           # a second project input

	res <- renderReport(qmd, quiet = TRUE)
	expect_equal(nrow(res), 1L)
	expect_equal(res$file, normalizePath(file.path(proj, "_output", "sub", "report.docx"), winslash = "/"))
	expect_equal(res$cellsClosed, 1L)
	expectRepairedDocx(res$file, comments = 2)
})

test_that("renderReport warns when a Word render leaves no file it can find", {
	skipUnlessQuarto()
	qmd <- localFixture()
	elsewhere <- withr::local_tempdir()
	local_mocked_bindings(.renderOutputDirs = function(...) normalizePath(elsewhere, winslash = "/"))
	expect_warning(res <- renderReport(qmd, quiet = TRUE), "found no Word file")
	expect_equal(nrow(res), 0L)
})

test_that("renderReport leaves non-Word outputs alone", {
	skipUnlessQuarto()
	qmd <- localFixture()
	expect_no_warning(res <- renderReport(qmd, output_format = "html", quiet = TRUE))
	expect_equal(nrow(res), 0L)
	expect_true(file.exists(sub("\\.qmd$", ".html", qmd)))
})
