



## NADA (CodeIgniter) sends client-side redirects via the `Refresh:` HTTP
## header (e.g. `Refresh: 0;url=https://...`). libcurl/httr do NOT follow
## those automatically -- only browsers do, by treating it as the equivalent
## of <meta http-equiv="refresh">. As a result, every authenticated POST or
## GET that uses CodeIgniter's `redirect($url, 'refresh')` helper lands us
## on a 200 with `Content-Length: 0` and a Refresh header. This helper
## follows up to `max` such headers using the same handle/cookie jar so we
## end up with the real page content.
.follow_refresh <- function(resp, hndl, max = 5) {
	for (i in seq_len(max)) {
		ref <- resp$headers[["refresh"]]
		if (is.null(ref) || !nzchar(ref)) break
		# Format is `<seconds>;url=<absolute or relative URL>` (case-insensitive).
		m <- regmatches(ref, regexec("(?i)url=(.+)$", ref))[[1]]
		if (length(m) < 2) break
		url <- trimws(m[2])
		# Strip surrounding quotes if present.
		url <- gsub('^["\']|["\']$', "", url)
		if (!nzchar(url)) break
		resp <- httr::GET(url, handle = hndl)
	}
	resp
}

## Save a verbose dump of an httr response: status, headers, body length and
## the raw body (which we then also try to decode as UTF-8 text). Useful when
## the high-level `httr::content(..., as="text")` returns nothing so we can
## tell whether the body really was empty or whether decoding failed.
.lsms_dump <- function(resp, debug_path, name) {
	if (is.null(debug_path)) return(invisible(NULL))
	f <- file.path(debug_path, paste0(name, ".txt"))
	body <- tryCatch(httr::content(resp, as = "raw"), error = function(e) raw(0))
	if (is.null(body)) body <- raw(0)
	text <- tryCatch(rawToChar(body), error = function(e) sprintf("<%d non-text bytes>", length(body)))
	hdrs <- paste(sprintf("%s: %s", names(resp$headers), unlist(resp$headers, use.names = FALSE)),
	              collapse = "\n")
	url <- if (is.null(resp$url)) "?" else resp$url
	cat(sprintf("URL: %s\nStatus: %s\nBody length (bytes): %d\n--- Headers ---\n%s\n--- Body ---\n%s\n",
	            url, resp$status_code, length(body), hdrs, text),
	    file = f)
	# Also save the raw body next to the dump for inspection in a browser.
	writeBin(body, file.path(debug_path, paste0(name, ".bin")))
	invisible(NULL)
}

## Probe whether the current handle is authenticated against the WB microdata
## catalog. NADA's user-bar template (themes/nada52/user-bar.php) only renders
## an `auth/logout` link when `$this->session->userdata('username')` is set,
## so its presence is a reliable "logged in" signal.
.lsms_is_logged_in <- function(hndl, debug_path = NULL) {
	# /index.php redirects (via Refresh:) to /home for everybody, so probe
	# /home directly. The user-bar template only renders the `auth/logout`
	# link for sessions that are actually authenticated.
	r <- httr::GET("https://microdata.worldbank.org/home", handle = hndl)
	r <- .follow_refresh(r, hndl)
	.lsms_dump(r, debug_path, "lsms_probe")
	html <- httr::content(r, as = "text", encoding = "UTF-8")
	if (is.null(html) || !nzchar(html)) return(FALSE)
	grepl('href="[^"]*/auth/logout"', html, perl = TRUE)
}

## Pull the (csrf_name, csrf_value) pair out of any NADA-rendered login form.
## Returns a 2-element character vector or NULL if the form cannot be parsed.
.lsms_extract_csrf <- function(html) {
	if (is.null(html) || !nzchar(html)) return(NULL)
	# Tolerant of arbitrary whitespace between attributes.
	cn <- regmatches(html, regexpr('(?<=name="csrf_name")\\s+value="[^"]+',  html, perl = TRUE))
	cv <- regmatches(html, regexpr('(?<=name="csrf_value")\\s+value="[^"]+', html, perl = TRUE))
	cn <- sub('^\\s*value="', "", cn)
	cv <- sub('^\\s*value="', "", cv)
	if (length(cn) != 1 || length(cv) != 1 || !nzchar(cn) || !nzchar(cv)) return(NULL)
	c(cn, cv)
}

.lsms_login <- function(username, password, hndl, debug_path = NULL) {
	# The World Bank microdata catalog login is a TWO-STEP wizard, both steps
	# CSRF-protected via Slim\Csrf\Guard (see application/libraries/
	# Nada_csrf.php upstream). Each form render mints a fresh one-time token
	# stored in the PHP session; both steps must share the `ihsn_nada` cookie.
	#
	#   Step 1: POST /auth/login   with `email` + csrf_name + csrf_value
	#           -> Refresh: ...    /auth/password
	#   Step 2: POST /auth/password with `password` + csrf_name + csrf_value
	#                              (a NEW pair, freshly minted on the password page)
	#           -> Refresh: ...    /home or original destination
	#
	# Posting `password` to step 1 is silently ignored by NADA, which is why
	# a single-shot POST appears to "succeed" yet leaves the session unauth'd.
	wb            <- "https://microdata.worldbank.org"
	url_email     <- paste0(wb, "/index.php/auth/login")
	url_password  <- paste0(wb, "/index.php/auth/password")

	# --- Step 0: fetch the email form to seed the session + grab CSRF -------
	g <- httr::GET(url_email, handle = hndl)
	.lsms_dump(g, debug_path, "lsms_login_get")
	loginpage <- httr::content(g, as = "text", encoding = "UTF-8")
	if (is.null(loginpage) || !nzchar(loginpage)) {
		stop("LSMS login: empty response from ", url_email, " (status ", g$status_code, ").")
	}
	cj <- tryCatch(curl::handle_cookies(hndl$handle), error = function(e) NULL)
	if (!is.null(cj) && !any(cj$name == "ihsn_nada")) {
		stop("LSMS login: no session cookie set; check that 'httr' and 'curl' are up to date.")
	}
	csrf <- .lsms_extract_csrf(loginpage)
	if (is.null(csrf)) {
		stop("LSMS login: could not extract CSRF token from the email form.")
	}

	# --- Step 1: POST email -------------------------------------------------
	p1 <- httr::POST(url_email,
	                 body = list(email = username, submit = "Login",
	                             csrf_name = csrf[1], csrf_value = csrf[2]),
	                 encode = "form", handle = hndl)
	p1 <- .follow_refresh(p1, hndl)
	.lsms_dump(p1, debug_path, "lsms_login_post")
	if (p1$status != 200) {
		stop("LSMS login (email step): HTTP status ", p1$status, ".")
	}
	pwpage <- httr::content(p1, as = "text", encoding = "UTF-8")
	if (is.null(pwpage)) pwpage <- ""

	# Was the email accepted? On success NADA renders the password form (which
	# has a `name="password"` input). On rejection it re-renders the email form.
	if (!grepl('name="password"', pwpage, fixed = TRUE)) {
		stop("LSMS login: email '", username, "' was rejected.")
	}

	csrf2 <- .lsms_extract_csrf(pwpage)
	if (is.null(csrf2)) {
		stop("LSMS login: could not extract CSRF token from the password form.")
	}

	# --- Step 2: POST password ---------------------------------------------
	p2 <- httr::POST(url_password,
	                 body = list(password = password, submit = "Login",
	                             csrf_name = csrf2[1], csrf_value = csrf2[2]),
	                 encode = "form", handle = hndl)
	p2 <- .follow_refresh(p2, hndl)
	.lsms_dump(p2, debug_path, "lsms_login_post2")
	if (p2$status != 200) {
		stop("LSMS login (password step): HTTP status ", p2$status, ".")
	}

	# --- Verify -------------------------------------------------------------
	if (!.lsms_is_logged_in(hndl, debug_path = debug_path)) {
		stop("LSMS login: password rejected. Verify the credentials in passwords.R ",
		     "by logging in manually at https://microdata.worldbank.org/auth/login")
	}
	invisible(TRUE)
}


## Find the best microdata download URL on a NADA /get-microdata page.
## Returns a single absolute URL or NULL if none could be located.
##
## Tries the modern (NADA 5.4+) markup first, where each microdata file is
## rendered as
##   <div ... data-file-type="microdata">
##       <span class="resource-info" ...> ... <title text> ...</span>
##       ...
##       <a class="download ..." href="<base>/catalog/<sid>/download/<rid>"
##          data-filename="<filename>" data-extension="<ext>" ...>
## Falls back to the old layout (a "Data in CSV" / "Data in ASCII" label
## followed within ~10 lines by an `href="..."` and `title="..."`).
.lsms_find_data_url <- function(html) {
	## --- Modern markup -------------------------------------------------
	## Pull out every download anchor whose href points to a
	## /catalog/<sid>/download/<rid> URL. Attribute order varies:
	## some pages put class before href, others put href first.
	a_pat <- "<a\\b[^>]*>"
	tags <- regmatches(html, gregexpr(a_pat, html, perl = TRUE))[[1]]
	is_dl <- grepl('class="[^"]*\\bdownload\\b', tags, perl = TRUE)
	hrefs <- ifelse(grepl('href="https?://[^"]+/catalog/[0-9]+/download/[0-9]+', tags, perl = TRUE),
		sub('.*href="([^"]+)".*', "\\1", tags), NA_character_)
	keep <- is_dl & !is.na(hrefs)
	if (any(keep)) {
		tags <- tags[keep]
		hrefs <- sub('.*href="([^"]+)".*', "\\1", tags)
		## one tag per href; later copies repeat the same file
		tags <- tags[!duplicated(hrefs)]
		hrefs <- hrefs[!duplicated(hrefs)]
		fnames <- ifelse(grepl('data-filename="', tags),
		                 sub('.*data-filename="([^"]*)".*', "\\1", tags), "")
		exts <- ifelse(grepl('data-extension="', tags),
		               sub('.*data-extension="([^"]*)".*', "\\1", tags), "")
		## Uganda UNPS 2015-2016, catalog 3460: the CSV zip downloads truncated.
		## Use the Stata 14 zip for this study only.
		if (any(grepl("/catalog/3460/download/", hrefs, fixed = TRUE))) {
			stata14 <- grepl("STATA14", fnames, ignore.case = TRUE)
			if (!any(stata14)) return(NULL)
			return(hrefs[which(stata14)[1]])
		}
		## Prefer CSV, then ASCII, then English Stata, then other Stata, then anything else.
		score <- ifelse(grepl("csv", fnames, ignore.case = TRUE) | tolower(exts) == "csv", 5L,
			ifelse(grepl("ascii", fnames, ignore.case = TRUE) | tolower(exts) == "asc", 4L,
			ifelse(grepl("stata", fnames, ignore.case = TRUE) & grepl("english", fnames, ignore.case = TRUE), 3L,
			ifelse(grepl("stata", fnames, ignore.case = TRUE), 2L, 1L))))
		i <- which.max(score)
		return(hrefs[i])
	}
	## --- Legacy markup -------------------------------------------------
	x <- unlist(strsplit(gsub("\t|\r", "", html), "\n"))
	i <- grep("Data in CSV", x)
	if (length(i) == 0) i <- grep("Data in ASCII", x)
	if (length(i) == 0) return(NULL)
	x <- x[i[1]:min(length(x), i[1] + 10)]
	j <- grep("href=", x)
	if (length(j) == 0) return(NULL)
	x <- x[j[1]:min(length(x), j[1] + 1)]
	x <- gsub("href=|title=", "", x)
	paste0(trimws(gsub('\"', "", x)), collapse = "/")
}

## Detect whether a NADA tab page is showing the "Login to access data" wall,
## i.e. the user is not authenticated. Returns TRUE if so.
.lsms_login_wall <- function(html) {
	grepl("Login to access data", html, fixed = TRUE) ||
	grepl('href="[^"]*/auth/login[^"]*">\\s*Login\\s*</a>', html, perl = TRUE)
}


## End-to-end probe to diagnose authentication problems against the WB
## microdata catalog. Saves a verbose dump of every request (login GET,
## login POST and the post-login probe) into `path` and returns invisibly
## a TRUE/FALSE indicating whether the handle ended up authenticated.
##
## Usage from an interactive R session, e.g.:
##   source("passwords.R")
##   yuri:::debug_lsms(p$username, p$password, "C:/temp/lsms-debug")
debug_lsms <- function(username, password, path = tempdir()) {
	dir.create(path, FALSE, TRUE)
	cat("Writing debug dumps to: ", normalizePath(path, mustWork = FALSE), "\n")
	hndl <- httr::handle("https://microdata.worldbank.org")
	ok <- tryCatch({
		.lsms_login(username, password, hndl, debug_path = path)
		TRUE
	}, error = function(e) {
		cat("login error: ", conditionMessage(e), "\n", sep = "")
		FALSE
	})
	cj <- tryCatch(curl::handle_cookies(hndl$handle), error = function(e) NULL)
	if (!is.null(cj)) {
		cat("--- cookies on handle after login ---\n")
		print(cj[, c("domain", "name", "value")])
	}
	cat("--- authenticated according to probe? ", .lsms_is_logged_in(hndl, debug_path = path), "\n", sep = "")
	cat("Files written:\n")
	print(list.files(path, full.names = FALSE))
	invisible(ok)
}


## Read a named control from the NADA access-application form.
.lsms_form_control <- function(form, name) {
	pat <- paste0("(?is)<(?:input|textarea)\\b[^>]*\\bname=\"", name, "\"[^>]*>")
	tag <- regmatches(form, regexpr(pat, form, perl = TRUE))
	if (length(tag) != 1L || !nzchar(tag)) return(NULL)
	if (grepl("(?i)^<textarea", tag, perl = TRUE)) {
		body <- sub(paste0("(?is)^<textarea\\b[^>]*>|</textarea>.*$"), "", 
			regmatches(form, regexpr(paste0("(?is)<textarea\\b[^>]*\\bname=\"", name, "\"[^>]*>.*?</textarea>"), form, perl = TRUE)),
			perl = TRUE)
		return(body)
	}
	val <- regmatches(tag, regexpr('(?i)\\bvalue="[^"]*"', tag, perl = TRUE))
	if (length(val) != 1L || !nzchar(val)) return("")
	sub('"$', "", sub('(?i)^value="', "", val, perl = TRUE), perl = TRUE)
}

## Parse the public-use access application. Returns NULL when the page is not that form.
.lsms_access_form <- function(html) {
	if (is.null(html) || !grepl("Application for Access to a Public Use Dataset", html, fixed = TRUE)) {
		return(NULL)
	}
	form <- regmatches(html, regexpr("(?is)<form\\b[^>]*\\bid=\"orderform\"[^>]*>.*?</form>", html, perl = TRUE))
	if (length(form) != 1L || !nzchar(form)) return(NULL)
	open <- regmatches(form, regexpr("(?is)<form\\b[^>]*>", form, perl = TRUE))
	action <- ""
	am <- regmatches(open, regexpr('(?i)\\baction="[^"]*"', open, perl = TRUE))
	if (length(am) == 1L && nzchar(am)) action <- sub('"$', "", sub('(?i)^action="', "", am, perl = TRUE), perl = TRUE)
	fields <- list(
		ncsrf = .lsms_form_control(form, "ncsrf"),
		surveytitle = .lsms_form_control(form, "surveytitle"),
		surveyid = .lsms_form_control(form, "surveyid"),
		id = .lsms_form_control(form, "id")
	)
	list(
		action = action,
		fields = fields,
		need_abstract = !is.null(.lsms_form_control(form, "abstract")),
		need_agree = !is.null(.lsms_form_control(form, "chk_agree")),
		form = form
	)
}

.lsms_stored_abstract <- function(abstract = NULL) {
	if (!is.null(abstract)) {
		abstract <- trimws(as.character(abstract)[1])
		if (nzchar(abstract)) return(abstract)
	}
	stored <- tryCatch(.yuri_environment$LSMS$abstract, error = function(e) NULL)
	if (is.null(stored)) return(NULL)
	stored <- trimws(as.character(stored)[1])
	if (!nzchar(stored)) return(NULL)
	stored
}

## Names of access-form fields the downloader cannot fill from the page or from stored settings.
.lsms_access_missing <- function(html, abstract = NULL) {
	frm <- .lsms_access_form(html)
	if (is.null(frm)) return(character())
	missing <- character()
	if (is.null(frm$fields$ncsrf) || !nzchar(frm$fields$ncsrf)) missing <- c(missing, "ncsrf")
	if (isTRUE(frm$need_abstract) && is.null(.lsms_stored_abstract(abstract))) {
		missing <- c(missing, "abstract")
	}
	missing
}

## Submit the access application once, using the logged-in session.
## Stops before posting when a required field is not available.
.lsms_submit_access <- function(html, hndl, page_url, abstract = NULL) {
	frm <- .lsms_access_form(html)
	if (is.null(frm)) {
		stop("LSMS access form: no application form found at ", page_url, call. = FALSE)
	}
	missing <- .lsms_access_missing(html, abstract)
	if (length(missing)) {
		stop("LSMS access form needs information that is not available to the downloader: ",
			paste(missing, collapse = ", "),
			". The form requires a short description of the research project (abstract). ",
			"Supply it as LSMS abstract before the form can be submitted.",
			call. = FALSE)
	}
	body <- list(
		ncsrf = frm$fields$ncsrf,
		surveytitle = if (is.null(frm$fields$surveytitle)) "" else frm$fields$surveytitle,
		surveyid = if (is.null(frm$fields$surveyid)) "" else frm$fields$surveyid,
		id = if (is.null(frm$fields$id)) "" else frm$fields$id,
		abstract = .lsms_stored_abstract(abstract)
	)
	if (isTRUE(frm$need_agree)) body$chk_agree <- "on"
	body$submit <- "Submit"
	action <- frm$action
	if (!nzchar(action)) action <- page_url
	resp <- httr::POST(action, body = body, encode = "form", handle = hndl)
	resp <- .follow_refresh(resp, hndl)
	out <- tryCatch(httr::content(resp, as = "text", encoding = "UTF-8"), error = function(e) "")
	if (is.null(out)) out <- ""
	attr(out, "status") <- resp$status_code
	out
}

get_LSMS <- function(uri, path, username, password, cache=TRUE, abstract=NULL) {

	fok <- file.path(path, "ok.txt")
	if (cache && file.exists(fok)) {
		ff <- list.files(path, recursive=TRUE, full.names=TRUE)
		# A previous failed download may have left ok.txt without microdata.
		has_data <- any(grepl("\\.(csv|dta|sav|zip)$", ff, ignore.case = TRUE))
		if (has_data) return(ff)
	}
	if (is.null(username) || is.null(password)) {
		stop("LSMS credentials not found. Add them to passwords.R, e.g.:\n",
		     "  pwds <- function() list(LSMS = c(username=\"you@example.com\", password=\"...\"))\n",
		     "Register for an account at https://microdata.worldbank.org/auth/register",
		     call. = FALSE)
	}


	dir.create(path, FALSE, FALSE)
	# Share cookies across login + all subsequent GETs.
	hndl <- httr::handle("https://microdata.worldbank.org")
	# Save HTTP dumps to a temp dir; if login fails, copy them next to the
	# dataset so the user can share them. On success, they're discarded.
	dbg <- tempfile("lsms-dbg-"); dir.create(dbg)
	on.exit(unlink(dbg, recursive = TRUE), add = TRUE)
	tryCatch(.lsms_login(username, password, hndl, debug_path = dbg),
	         error = function(e) {
	             try(file.copy(list.files(dbg, full.names = TRUE), path,
	                           overwrite = TRUE), silent = TRUE)
	             stop(e)
	         })

	uhtml <- paste0("https://doi.org/", gsub("doi:", "", uri))
	z <- httr::GET(uhtml, handle = hndl)

	zurl <- gsub("0;url=", "", z$headers$refresh)
	url <- paste0(zurl, "/get-microdata")
	gm <- .follow_refresh(httr::GET(url, handle = hndl), hndl)
	r <- httr::content(gm, as="text", encoding = "UTF-8")
	if (is.null(r) || !nzchar(r)) {
		.lsms_dump(gm, path, "get-microdata-empty")
		stop("LSMS: empty response from ", url, " (status ", gm$status_code, ").")
	}
	if (.lsms_login_wall(r)) {
		stop("LSMS login: not authenticated when fetching ", url,
		     " (the page shows 'Login to access data').")
	}

	durl <- .lsms_find_data_url(r)
	if (is.null(durl) && !is.null(.lsms_access_form(r))) {
		# One submission only. A rejected application is saved and not retried.
		r <- .lsms_submit_access(r, hndl, url, abstract)
		if (.lsms_login_wall(r)) {
			stop("LSMS login: not authenticated after the access application at ", url,
			     " (the page shows 'Login to access data').")
		}
		durl <- .lsms_find_data_url(r)
		if (is.null(durl)) {
			try(writeLines(r, file.path(path, "get-microdata.html")), silent = TRUE)
			st <- attr(r, "status")
			if (is.null(st)) st <- "unknown"
			stop("LSMS access form: submission did not return a download link (HTTP ",
				st, "). The response was saved as get-microdata.html.",
				call. = FALSE)
		}
	}
	if (is.null(durl)) {
		haveData <- FALSE
		# Save the page so we can adapt the parser if the markup changes again.
		try(writeLines(r, file.path(path, "get-microdata.html")), silent = TRUE)
		warning("these files need to be downloaded manually")
	} else {
		haveData <- TRUE
		g <- httr::GET(durl, handle = hndl)
		# Prefer the server-supplied filename if available.
		cd <- g$headers[["content-disposition"]]
		fname <- if (!is.null(cd) && grepl('filename=', cd)) {
			gsub('.*filename="?([^";]+)"?.*', "\\1", cd)
		} else {
			basename(sub("\\?.*$", "", durl))
		}
		fout <- file.path(path, fname)
		writeBin(httr::content(g, "raw"), fout)
		if (grepl("\\.zip$", fout, ignore.case = TRUE)) {
			try(utils::unzip(fout, exdir = path), silent = TRUE)
		}
	}

	url <- paste0(zurl, "/study-description")
	r <- httr::content(.follow_refresh(httr::GET(url, handle = hndl), hndl),
	                   as="text", encoding = "UTF-8")
	if (is.null(r)) r <- ""
	writeLines(r, file.path(path, "study-description.html"))

	url <- paste0(zurl, "/related-materials")
	r <- httr::content(.follow_refresh(httr::GET(url, handle = hndl), hndl),
	                   as="text", encoding = "UTF-8")
	if (is.null(r)) r <- ""
	x <- trimws(unlist(strsplit(gsub("\t|\r", "", r), "\n")))
	x <- x[grep(paste0('href=\"', zurl, "/download"), x)]
	p <- grep("pdf", x, value=TRUE)
	# only attempt PDF parsing/download if entries match the expected
	# `title="..." href="..."` pattern; some studies expose related materials
	# in a different layout that would otherwise crash strsplit.
	p <- p[grepl('title=\"', p) & grepl('\" href=\"', p)]
	if (length(p) > 0) {
		s <- sapply(strsplit(p, 'title=\"'), function(i) i[[2]])
		z <- strsplit(s, '\" href=\"')
		pdf <- sapply(z, function(i) i[[1]])
		updf <- sapply(z, function(i) strsplit(i[[2]], '\">')[[1]][1])
		fpdf <- gsub(" ", "%20", paste0(updf, "/", pdf))
		dp <- file.path(path, "docs")
		dir.create(dp, FALSE, FALSE)
		for (f in fpdf) {
			try(utils::download.file(f, file.path(dp, basename(f)), mode="wb", quiet=TRUE), silent=TRUE)
		}
	}
	
	if (haveData) {
		writeLines(c(utils::timestamp(quiet=TRUE), uri), fok)
		return(list.files(path, recursive=TRUE, full.names=TRUE))
	} else {
		return(NULL)
	}
}



# Citation from the saved LSMS catalog page, in the same form as get_citation().
# Returns NA when the catalog page does not name both a title and a creator.
lsms_catalog_citation <- function(mf, uri, date_published) {
	txt <- paste(mf, collapse="\n")
	blk <- regmatches(txt, regexpr("(?s)<script type=\"application/ld\\+json\">.*?</script>", txt, perl=TRUE))
	if (length(blk) != 1L) return(NA_character_)
	js <- sub("(?s)^<script type=\"application/ld\\+json\">\\s*", "", blk, perl=TRUE)
	js <- sub("(?s)\\s*</script>$", "", js, perl=TRUE)
	rec <- tryCatch(jsonlite::fromJSON(js, simplifyVector=FALSE), error=function(e) NULL)
	if (is.null(rec)) return(NA_character_)

	titl <- rec[["name"]]
	if (is.null(titl) || length(titl) != 1L || is.na(titl) || !nzchar(trimws(titl))) {
		return(NA_character_)
	}
	titl <- trimws(titl)

	cr <- rec[["creator"]]
	if (is.null(cr)) return(NA_character_)
	if (is.list(cr) && !is.null(cr[["name"]]) && !is.list(cr[["name"]])) cr <- list(cr)
	aut <- vapply(cr, function(z) {
		if (is.list(z) && !is.null(z[["name"]])) trimws(as.character(z[["name"]])[1]) else NA_character_
	}, character(1))
	aut <- aut[!is.na(aut) & nzchar(aut)]
	if (!length(aut)) return(NA_character_)

	vers <- NA_character_
	vhit <- grep("DDI Document version", mf)
	if (length(vhit) > 0L) {
		vchunk <- paste(mf[vhit[1]:min(length(mf), vhit[1] + 6L)], collapse=" ")
		vm <- regmatches(vchunk, regexpr("Version\\s+[0-9][0-9.]*", vchunk))
		if (length(vm) == 1L && nzchar(vm)) vers <- sub("^Version\\s+", "", vm)
	}

	dat <- date_published
	if ((is.na(dat) || !nzchar(dat)) && !is.null(rec[["dateCreated"]]) && nzchar(rec[["dateCreated"]])) {
		dat <- rec[["dateCreated"]]
	}

	meta <- data.frame(
		title = titl,
		date_published = dat,
		version = vers,
		publisher = NA_character_,
		authors = paste(aut, collapse="; "),
		stringsAsFactors = FALSE
	)
	get_citation(meta, uri)
}


LSMS_metadata <- function(uri, group, path, major, minor, ...) {

	suri <- yuri::simpleURI(uri)
	mf <- readLines(file.path(path, "data/raw", group, suri, "study-description.html"))
	tit <- gsub("<title>|</title>", "", grep("<title>", mf, value=TRUE))
	hit <- grep("Date of Metadata Production", mf)
	if (length(hit) == 0L) {
		dat <- NA
	} else {
		# The date may sit on the label line or a few lines below it.
		chunk <- paste(mf[hit[1]:min(length(mf), hit[1] + 6L)], collapse = " ")
		mdat <- regmatches(chunk, regexpr("[0-9]{4}-[0-9]{2}(-[0-9]{2})?", chunk))
		dat <- if (length(mdat) == 1L && nzchar(mdat)) mdat else NA
	}
	des <- trimws(grep("Abstract", mf, value=TRUE)[1])
	des <- strsplit(des, "Geographic coverage")[[1]][1]
	des <- gsub('\"|\\\\r|\\\\n', "", des)
	des <- gsub("description: Abstract---------------------------", "", des)

	m <- data.frame(
		dataset_id = suri,
		uri=uri,
		license="acknowledge source, no redistribution, report data use",
		title= tit,
		authors=NA,
		authors_email=NA,
		authors_orcid=NA,
		publication=NA,
		date_published=dat,
		description=des,
		data_citation=lsms_catalog_citation(mf, uri, dat),
		project = "LSMS-ISA",
		data_type = "survey"
	)
	
	d <- data.frame(list(...))
	d$draft <- NULL
	
	if (nrow(d) == 1) {
		m[names(d)] <- d
	} else if (nrow(d) > 1) {
		warning("additional arguments must all have length 1")
	}
	m
		
}

