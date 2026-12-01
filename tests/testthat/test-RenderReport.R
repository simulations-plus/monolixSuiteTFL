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
})

# --- .docxModernComments -------------------------------------------------------

syntheticParts <- function(nComments = 2) {
	comment <- function(i, author) sprintf(
		'<w:comment w:id="%d" w:author="%s" w:date="2026-01-0%dT00:00:00Z"><w:p><w:r><w:t>c%d</w:t></w:r></w:p><w:p><w:r><w:t>end</w:t></w:r></w:p></w:comment>',
		i, author, i, i)
	authors <- c("Monolix Agent", "Jane Q Reviewer", "Monolix Agent")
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
	p <- syntheticParts(3)
	res <- do.call(.docxModernComments, p)

	expect_equal(res$comments, 3L)
	expect_equal(res$paragraphIds, 1L)                     # <w:p> without id; <w:p/> and the one with an id are left
	expect_match(res$doc, '<w:p w14:paraId="[0-9A-F]{8}" w14:textId="[0-9A-F]{8}"><w:r/>', perl = TRUE)
	expect_match(res$doc, 'mc:Ignorable="w14"', fixed = TRUE)

	# the paraId goes on the last paragraph of each comment, and is listed in the new parts
	pids <- regmatches(res$commentsXml, gregexpr('(?<=w14:paraId=")[0-9A-F]{8}', res$commentsXml, perl = TRUE))[[1]]
	expect_length(pids, 3)
	expect_false("10000001" %in% pids)                     # already used in the body
	expect_match(res$commentsXml, '<w:p w14:paraId="[0-9A-F]{8}" w14:textId="77777777"><w:r><w:t>end', perl = TRUE)
	expect_match(res$commentsXml, 'w:initials="MA"', fixed = TRUE)
	expect_match(res$commentsXml, 'w:initials="JQR"', fixed = TRUE)

	expect_setequal(names(res$newParts), c("word/commentsExtended.xml", "word/commentsIds.xml",
																				 "word/commentsExtensible.xml", "word/people.xml"))
	for (id in pids) expect_match(res$newParts[["word/commentsExtended.xml"]], id, fixed = TRUE)
	expect_match(res$newParts[["word/commentsExtensible.xml"]], 'w16cex:dateUtc="2026-01-02T00:00:00Z"', fixed = TRUE)
	people <- res$newParts[["word/people.xml"]]
	expect_equal(lengths(regmatches(people, gregexpr("<w15:person ", people, fixed = TRUE))), 2L)  # unique authors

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

test_that(".docxModernComments keeps existing document ids and changes nothing without comments", {
	p <- syntheticParts(1)
	p$settings <- '<w:settings xmlns:w="W"><w15:docId w15:val="{X}"/></w:settings>'
	expect_identical(do.call(.docxModernComments, p)$settings, p$settings)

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
})

test_that(".renderOutputDirs adds the --output-dir folder relative to the input", {
	d <- withr::local_tempdir()
	qmd <- file.path(d, "r.qmd"); writeLines("", qmd)
	dirs <- .renderOutputDirs(qmd, c("--output-dir", "out"))
	expect_length(dirs, 2)
	expect_equal(dirs[1], normalizePath(d, winslash = "/"))
	expect_equal(dirs[2], file.path(dirs[1], "out"))
	expect_equal(.renderOutputDirs(qmd), dirs[1])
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

test_that("renderReport repairs an output_file, which Quarto writes to the working directory", {
	skipUnlessQuarto()
	qmd <- localFixture()
	wd <- withr::local_tempdir()
	withr::local_dir(wd)
	res <- renderReport(qmd, output_file = "named.docx", quiet = TRUE)
	expect_equal(nrow(res), 1L)
	expect_equal(res$file, normalizePath(file.path(wd, "named.docx"), winslash = "/"))
	expect_equal(res$cellsClosed, 1L)
	expectRepairedDocx(res$file, comments = 2)
})

test_that("renderReport leaves non-Word outputs alone", {
	skipUnlessQuarto()
	qmd <- localFixture()
	res <- renderReport(qmd, output_format = "html", quiet = TRUE)
	expect_equal(nrow(res), 0L)
	expect_true(file.exists(sub("\\.qmd$", ".html", qmd)))
})
