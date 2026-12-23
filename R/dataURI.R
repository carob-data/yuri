# Author: Robert J. Hijmans
# 2019-2026
# license GPLv3


.yuri_environment <- new.env(parent=emptyenv())
.yuri_environment$ipv4_hosts <- character()


# Replaceable hint shown by yuri's authentication-related error messages.
# Stand-alone callers see the default prose mentioning yuri::authenticate(...);
# wrapper packages (e.g. carobiner) can register a one-line replacement with
# yuri::set_auth_advice("...").
set_auth_advice <- function(advice = NULL) {
	if (!is.null(advice) && !is.character(advice)) {
		stop("set_auth_advice: 'advice' must be NULL or a character string", call. = FALSE)
	}
	if (is.character(advice)) advice <- paste(advice, collapse = "\n")
	.yuri_environment$auth_advice <- advice
	invisible()
}

.auth_advice <- function(default = "") {
	v <- .yuri_environment$auth_advice
	if (is.null(v)) default else v
}


authenticate <- function(x) {
	if (!is.list(x) || is.data.frame(x)) {
		stop("authenticate: 'x' must be a named list")
	}
	if (length(x) == 0L) return(invisible(TRUE))
	nms <- toupper(names(x))
	if (is.null(nms) || any(!nzchar(nms))) {
		stop("authenticate: 'x' must be named by service")
	}
	known <- c("DRYAD", "LSMS", "DATAVERSE")
	bad <- setdiff(nms, known)
	if (length(bad) > 0) {
		stop("authenticate: unsupported service(s): ", paste(bad, collapse = ", "),
			". Known services: ", paste(known, collapse = ", "))
	}
	for (i in seq_along(x)) {
		svc <- nms[i]
		v <- as.list(x[[i]])
		if (svc %in% c("DRYAD", "LSMS")) {
			if (is.null(v$username) || is.null(v$password)) {
				stop("authenticate: ", svc, " requires 'username' and 'password'")
			}
			stored <- list(
				username = as.character(v$username)[1],
				password = as.character(v$password)[1]
			)
			# Optional intended-use text for the LSMS public-use access form.
			# Login itself still needs only username and password.
			if (svc == "LSMS" && !is.null(v$abstract)) {
				stored$abstract <- as.character(v$abstract)[1]
			}
			.yuri_environment[[svc]] <- stored
		} else {
			.yuri_environment[[svc]] <- v
		}
	}
	invisible(TRUE)
}


filter_files <- function(x) { 
	x <- grep("\\.json$|\\.pdf$|\\.doc$|\\.docx$|\\.zip$|\\.gz$|\\.7z$|\\.rar$|\\.tar$|\\.tgz$|\\.tar\\.gz$", x, value=TRUE, invert=TRUE)
	# remove opened excel files
	grep("/~$", x, fixed=TRUE, invert=TRUE, value=TRUE)
}


writeOK <- function(path, uu) {
	stamp <- utils::timestamp(quiet=TRUE)
	writeLines(c(stamp, uu), file.path(path, "ok.txt"))
}

list_files <- function(path, recursive) {
	list.files(path, full.names=TRUE, all.files=TRUE, recursive=recursive, include.dirs=!recursive, no..=TRUE)
}


.dataverse_insecure_dl <- function(uu, fu) {
	grepl("worldagroforestry", uu) || grepl("cirad.fr", uu) || grepl("cipotato", uu) ||
		grepl("worldagroforestry", fu) || grepl("cirad.fr", fu) || grepl("cipotato", fu)
}


.dataverse_pick_guestbook_field <- function(field, env_names, default, arg = NULL) {
	if (!is.null(arg)) {
		ch <- as.character(arg)[1]
		if (nzchar(ch)) return(ch)
	}
	dv <- .yuri_environment$DATAVERSE
	if (is.list(dv)) {
		v <- dv[[field]]
		if (!is.null(v) && length(v) > 0L && nzchar(as.character(v)[1])) {
			return(as.character(v)[1])
		}
	}
	for (en in as.character(env_names)) {
		ev <- Sys.getenv(en, "")
		if (nzchar(ev)) return(ev)
	}
	default
}


.dataverse_resolve_api_token <- function(password = NULL) {
	if (!is.null(password)) {
		ch <- as.character(password)[1]
		if (nzchar(ch)) return(ch)
	}
	dv <- .yuri_environment$DATAVERSE
	if (is.list(dv)) {
		for (nm in c("token", "api_token", "password")) {
			v <- dv[[nm]]
			if (!is.null(v) && length(v) > 0L && nzchar(as.character(v)[1])) {
				return(as.character(v)[1])
			}
		}
	}
	for (en in c("YURI_DATAVERSE_PASSWORD", "DATAVERSE_API_TOKEN", "DATAVERSE_KEY")) {
		ev <- Sys.getenv(en, "")
		if (nzchar(ev)) return(ev)
	}
	NULL
}


# Resolve per-call authentication for a service.
# `authentication` may be:
#   NULL
#   list(DATAVERSE = list(...), DRYAD = list(...))  # same shape as authenticate()
#   list(name = ..., email = ..., token = ...)      # flat fields for this provider
.auth_for_service <- function(authentication, service) {
	if (is.null(authentication)) return(list())
	if (!is.list(authentication) || is.data.frame(authentication)) {
		stop("dataURI: 'authentication' must be NULL or a named list", call. = FALSE)
	}
	if (length(authentication) == 0L) return(list())
	nms <- names(authentication)
	known <- c("DRYAD", "LSMS", "DATAVERSE")
	if (!is.null(nms) && any(toupper(nms) %in% known)) {
		i <- match(toupper(service), toupper(nms))
		if (is.na(i)) return(list())
		return(as.list(authentication[[i]]))
	}
	as.list(authentication)
}

# First non-empty character value among field aliases in an auth list.
.auth_field <- function(auth, ...) {
	for (nm in c(...)) {
		v <- auth[[nm]]
		if (!is.null(v) && length(v) > 0L) {
			ch <- as.character(v)[1]
			if (nzchar(ch)) return(ch)
		}
	}
	NULL
}


.dataverse_http_get_to_file <- function(url, dest, insecure, api_token, timeout = 300) {
	hdr <- if (!is.null(api_token) && nzchar(api_token)) {
		c(`X-Dataverse-key` = api_token)
	} else {
		NULL
	}
	r <- .http_download(url, dest, insecure = insecure, headers = hdr, timeout = timeout)
	# Harvard Dataverse often returns HTTP 202 with an empty body when the API is unavailable
	if (r$status_code == 202L || r$status_code < 200L || r$status_code >= 300L) {
		stop("Dataverse request failed (HTTP ", r$status_code, "): ", url, call. = FALSE)
	}
	if (!file.exists(dest) || isTRUE(file.info(dest)$size < 1)) {
		stop("Dataverse request returned an empty response: ", url, call. = FALSE)
	}
	invisible(TRUE)
}


# Clear stop when a Dataverse metadata API call fails / returns no usable body.
.dataverse_api_unavailable_stop <- function(domain, detail = NULL) {
	is_hd <- grepl("dataverse\\.harvard\\.edu", domain, ignore.case = TRUE) ||
		grepl("harvard\\.edu", domain, ignore.case = TRUE)
	msg <- if (is_hd) {
		"Connection to the Harvard Dataverse API failed."
	} else {
		paste0("Connection to the Dataverse API failed (", domain,	").")
	}
	if (!is.null(detail) && nzchar(as.character(detail)[1])) {
		msg <- paste0(msg, " (", as.character(detail)[1], ")")
	}
	stop(msg, call. = FALSE)
}


# Download Dataverse dataset JSON metadata; stop with a clear message on failure.
.dataverse_fetch_dataset_json <- function(uu, tmpf, insecure_uu, api_token, domain) {
	ok <- TRUE
	err_detail <- NULL
	got <- try(.dataverse_http_get_to_file(uu, tmpf, insecure_uu, api_token, timeout = 90), silent = TRUE)
	if (inherits(got, "try-error")) {
		ok <- FALSE
		err_detail <- conditionMessage(attr(got, "condition"))
	}

	if (!ok || !file.exists(tmpf) || isTRUE(file.info(tmpf)$size < 1)) {
		.dataverse_api_unavailable_stop(domain, err_detail)
	}

	js <- try(readLines(tmpf, encoding = "UTF-8", warn = FALSE), silent = TRUE)
	if (inherits(js, "try-error") || length(js) < 1L) {
		.dataverse_api_unavailable_stop(domain, "empty or unreadable API response")
	}
	# Harvard (and some others) serve an HTML/XML maintenance page when the API is down
	if (grepl("^\\s*<(\\?xml|!DOCTYPE|html)", js[1], ignore.case = TRUE)) {
		.dataverse_api_unavailable_stop(domain, "API returned an HTML/XML page instead of JSON")
	}
	parsed <- try(jsonlite::fromJSON(js), silent = TRUE)
	if (inherits(parsed, "try-error")) {
		.dataverse_api_unavailable_stop(domain, "API response was not valid JSON")
	}
	if (is.list(parsed) && identical(parsed$status, "ERROR")) {
		stop(
			"Dataverse API error: ",
			if (!is.null(parsed$message)) parsed$message else "unknown error",
			call. = FALSE
		)
	}
	parsed
}


.dataverse_guestbook_stop_answers_or_token <- function(cq, any_restricted_files) {
	has_pwd_question <- FALSE
	if (is.data.frame(cq) && nrow(cq) > 0 && "type" %in% names(cq)) {
		t <- tolower(as.character(cq$type))
		has_pwd_question <- any(grepl("password", t, fixed = TRUE), na.rm = TRUE)
	}
	qtxt <- if (is.data.frame(cq) && nrow(cq) > 0 && "question" %in% names(cq)) {
		paste(as.character(cq$question), collapse = " ")
	} else {
		""
	}
	if (!has_pwd_question && nzchar(qtxt)) {
		has_pwd_question <- grepl("password", tolower(qtxt), fixed = TRUE)
	}
	# List the actual questions (id + text + type) so the caller knows exactly
	# what to put in their auth/passwords configuration.
	qlist <- ""
	if (is.data.frame(cq) && nrow(cq) > 0 && all(c("id", "question") %in% names(cq))) {
		ids   <- as.character(cq$id)
		qs    <- as.character(cq$question)
		types <- if ("type" %in% names(cq)) paste0(" [", as.character(cq$type), "]") else rep("", nrow(cq))
		qlist <- paste0("\nRequired guestbook questions:\n  ",
			paste0("- id = ", ids, ", \"", qs, "\"", types, collapse = "\n  "))
	}
	# Diagnostic: surface what DATAVERSE fields the user actually set, so
	# typos / mis-named keys (e.g. `answers1` instead of `answers`) are
	# obvious from the error message alone.
	have <- ""
	dv <- .yuri_environment$DATAVERSE
	if (is.list(dv) && length(dv) > 0L) {
		nms <- names(dv)
		nms <- nms[nzchar(nms)]
		if (length(nms) > 0L) {
			have <- paste0("\nDATAVERSE currently has: ", paste(nms, collapse = ", "),
				" (need an `answers` field).")
		}
	}
	gb_advice <- .auth_advice(
		"Register them via yuri::authenticate(list(DATAVERSE = list(answers = \"<answer>\"))) -- a single string answers all questions; a character vector or list pairs positionally; list(list(id = ID, value = \"...\"), ...) is the explicit form."
	)
	tok <- paste0(
		"Dataverse guestbook requires responses to custom questions. ",
		gb_advice,
		qlist,
		have
	)
	if (isTRUE(any_restricted_files) || isTRUE(has_pwd_question)) {
		tok_advice <- .auth_advice(
			"Downloads typically require a Dataverse API token: set environment variable DATAVERSE_API_TOKEN (or YURI_DATAVERSE_PASSWORD) or pass authentication = list(token = \"...\") to yuri::dataURI()."
		)
		tok <- paste0(
			"This dataset limits file access (restricted files and/or terms of access). ",
			tok_advice, " ",
			if (isTRUE(has_pwd_question) && !isTRUE(any_restricted_files)) {
				"The guestbook may include a password-style field; still provide answers for custom questions if required. "
			} else if (isTRUE(any_restricted_files)) {
				"After your account can access the files, you may still need guestbook answers. "
			} else {
				""
			},
			tok
		)
	}
	stop(tok, call. = FALSE)
}


.dataverse_guestbook_response_body <- function(guestbook_id, baseu, uu, name_arg = NULL, email_arg = NULL, institute_arg = NULL, api_token = NULL, any_restricted_files = FALSE) {
	tmpf <- tempfile()
	on.exit(unlink(tmpf), add = TRUE)
	gbu <- paste0(baseu, "/api/guestbooks/", guestbook_id)
	insecure <- .dataverse_insecure_dl(uu, gbu)
	.dataverse_http_get_to_file(gbu, tmpf, insecure, api_token, timeout = 90)
	gb_raw <- jsonlite::fromJSON(tmpf)
	if (!identical(gb_raw$status, "OK")) {
		stop("could not retrieve Dataverse guestbook ", guestbook_id)
	}
	gb <- gb_raw$data
	dv <- .yuri_environment$DATAVERSE
	if (!is.list(dv)) dv <- list()
	out <- list(
		name        = .dataverse_pick_guestbook_field("name",        c("YURI_DATAVERSE_USERNAME",  "DATAVERSE_GUESTBOOK_NAME"),         "unspecified",      arg = name_arg),
		email       = .dataverse_pick_guestbook_field("email",       c("YURI_DATAVERSE_EMAIL",     "DATAVERSE_GUESTBOOK_EMAIL"),        "guest@localhost",  arg = email_arg),
		institution = .dataverse_pick_guestbook_field("institution", c("YURI_DATAVERSE_INSTITUTE", "DATAVERSE_GUESTBOOK_INSTITUTION"),  "unspecified",      arg = institute_arg),
		position    = .dataverse_pick_guestbook_field("position",    c("YURI_DATAVERSE_POSITION",  "DATAVERSE_GUESTBOOK_POSITION"),     "unspecified",      arg = NULL)
	)
	# Dataverse server-side validates the email and rejects the whole request
	# with an opaque "required but not present (Email)" message; check upfront.
	if (!grepl("^[^@\\s]+@[^@\\s]+\\.[^@\\s]+$", out$email, perl = TRUE)) {
		stop("Dataverse guestbook email '", out$email, "' is not a valid address. ",
		     .auth_advice("Set a valid one via yuri::authenticate(list(DATAVERSE = list(email = \"...\")))."),
		     call. = FALSE)
	}
	cq <- gb$customQuestions
	if (is.data.frame(cq) && nrow(cq) > 0) {
		if (is.null(dv$answers)) {
			# only insist on answers when at least one custom question is
			# mandatory; optional questions can simply be left unanswered
			any_required <- TRUE
			if (!is.null(cq$required)) {
				any_required <- isTRUE(any(as.logical(cq$required), na.rm = TRUE))
			}
			if (any_required) {
				.dataverse_guestbook_stop_answers_or_token(cq, any_restricted_files)
			}
			out$answers <- list()
		} else {
			out$answers <- .dataverse_normalize_answers(dv$answers, cq)
		}
	} else {
		out$answers <- list()
	}
	out
}


# For "options" questions the server only accepts one of the predefined
# option values. Match case-insensitively and use the canonical spelling;
# drop non-matching answers to *optional* questions (answers are usually
# configured once, positionally, and cannot fit every guestbook); stop with
# the list of valid options when a *required* question gets an invalid answer.
.dataverse_validate_answers <- function(answers, cq) {
	if (is.null(cq$optionValues)) return(answers)
	ids <- as.character(cq$id)
	req <- rep(TRUE, nrow(cq))
	if (!is.null(cq$required)) {
		req <- as.logical(cq$required)
		req[is.na(req)] <- TRUE
	}
	keep <- rep(TRUE, length(answers))
	for (i in seq_along(answers)) {
		j <- match(as.character(answers[[i]]$id), ids)
		if (is.na(j)) next
		ov <- cq$optionValues[[j]]
		if (is.null(ov) || NROW(ov) == 0) next
		vals <- as.character(ov$value)
		v <- as.character(answers[[i]]$value)[1]
		k <- match(tolower(trimws(v)), tolower(trimws(vals)))
		if (!is.na(k)) {
			answers[[i]]$value <- vals[k]
		} else if (!req[j]) {
			keep[i] <- FALSE
		} else {
			stop("Guestbook answer '", v, "' is not a valid option for question \"",
				as.character(cq$question)[j], "\". Valid options: ",
				paste(vals, collapse = ", "), call. = FALSE)
		}
	}
	answers[keep]
}


# Dataverse expects the answer to a "textarea" question as a JSON *array* of
# strings; a scalar string makes the server fail with a ClassCastException
# (HTTP 500 "Internal server error"). See IQSS/dataverse issue #12446.
# Wrap those values in I() so jsonlite::toJSON(auto_unbox=TRUE) keeps the array.
.dataverse_wrap_answer_values <- function(answers, cq) {
	types <- rep("", nrow(cq))
	if (!is.null(cq$type)) types <- tolower(as.character(cq$type))
	names(types) <- as.character(cq$id)
	lapply(answers, function(a) {
		v <- as.character(a$value)
		if (isTRUE(types[as.character(a$id)] == "textarea")) {
			a$value <- I(v)
		} else {
			a$value <- v[1]
		}
		a
	})
}


.dataverse_finalize_answers <- function(answers, cq) {
	.dataverse_wrap_answer_values(.dataverse_validate_answers(answers, cq), cq)
}


# Accept several shorthand shapes for DATAVERSE$answers and return the
# canonical list(list(id = ..., value = ...), ...) form (paired positionally
# with `cq$id` when ids are not supplied):
#   - "single string"                    -> apply to every question
#   - c("a", "b")                        -> positional (one per question)
#   - list("a", "b")                     -> positional
#   - list(list(value = "a"), ...)       -> positional
#   - list(list(id = 123, value = "a"))  -> explicit (used as-is)
.dataverse_normalize_answers <- function(answers, cq) {
	if (is.null(answers)) return(NULL)
	n   <- nrow(cq)
	ids <- cq$id

	if (is.character(answers)) {
		if (length(answers) == 1L) answers <- rep(answers, n)
		if (length(answers) < n) {
			stop(sprintf("Got %d guestbook answer(s) but the dataset has %d question(s); supply at least %d.",
				length(answers), n, n), call. = FALSE)
		}
		# Extras beyond the number of questions are silently ignored.
		out <- lapply(seq_len(n), function(i) list(id = ids[i], value = answers[i]))
		return(.dataverse_finalize_answers(out, cq))
	}

	if (!is.list(answers)) {
		stop("DATAVERSE$answers must be a string, a character vector, or a list.", call. = FALSE)
	}

	# Explicit canonical form: every entry already has both id and value.
	explicit <- length(answers) > 0L && all(vapply(answers,
		function(a) is.list(a) && !is.null(a$id) && !is.null(a$value),
		logical(1)))
	if (explicit) return(.dataverse_finalize_answers(answers, cq))

	# Positional: each entry is a string or list(value = ...).
	vals <- vapply(answers, function(a) {
		if (is.character(a) && length(a) == 1L) return(a)
		if (is.list(a) && !is.null(a$value))    return(as.character(a$value)[1])
		NA_character_
	}, character(1))
	if (any(is.na(vals))) {
		stop("DATAVERSE$answers entries must each be a string, a list(value = ...), ",
		     "or a list(id = ..., value = ...).", call. = FALSE)
	}
	if (length(vals) < n) {
		stop(sprintf("Got %d guestbook answer(s) but the dataset has %d question(s); supply at least %d. ",
		             length(vals), n, n),
		     "Use a single string to apply one answer to every question, or list(list(id = ..., value = ...), ...) for explicit pairing.",
		     call. = FALSE)
	}
	# Extras beyond the number of questions are silently ignored.
	out <- lapply(seq_len(n), function(i) list(id = ids[i], value = vals[i]))
	.dataverse_finalize_answers(out, cq)
}


.dataverse_dataset_guestbook_id <- function(js) {
	gid <- js$data$guestbookId
	if (is.null(gid) || (length(gid) == 1L && is.na(gid))) {
		gid <- js$data$latestVersion$guestbookId
	}
	if (is.null(gid) || (length(gid) == 1L && is.na(gid))) {
		return(NULL)
	}
	as.integer(gid[[1]])
}


.dataverse_download_access_bundle <- function(fu, dest, uu, guestbook_body, api_token = NULL, timeout = 300) {
	insecure <- .dataverse_insecure_dl(uu, fu)
	if (is.null(guestbook_body)) {
		.dataverse_http_get_to_file(fu, dest, insecure, api_token, timeout = timeout)
		return(invisible(TRUE))
	}
	fu_post <- paste0(fu, "&signed=true")
	body <- list(guestbookResponse = guestbook_body)
	post_h <- httr::add_headers(`Content-Type` = "application/json")
	if (!is.null(api_token) && nzchar(api_token)) {
		post_h <- httr::add_headers(`Content-Type` = "application/json", `X-Dataverse-key` = api_token)
	}
	r <- .http_POST(fu_post,
		body = jsonlite::toJSON(body, auto_unbox = TRUE),
		post_h,
		insecure = insecure,
		timeout = 30
	)
	txt <- httr::content(r, as = "text", encoding = "UTF-8")
	j <- try(jsonlite::fromJSON(txt), silent = TRUE)
	if (inherits(j, "try-error") || is.null(j$status)) {
		stop("Dataverse guestbook POST failed (HTTP ", httr::status_code(r), "): ", substr(txt, 1, 500))
	}
	if (!identical(j$status, "OK")) {
		msg <- if (!is.null(j$message)) j$message else txt
		# Dataverse rejects an empty/malformed required field with the
		# (rather opaque) message "Guestbook Response entry is required but
		# not present (Email)". Translate to something actionable.
		m <- regmatches(msg, regexpr("required but not present \\(([^)]+)\\)", msg, perl = TRUE))
		if (length(m) == 1L && nzchar(m)) {
			fld <- tolower(sub(".*\\(([^)]+)\\).*", "\\1", m))
			gb <- guestbook_body
			val <- if (fld %in% names(gb)) gb[[fld]] else "<missing>"
			stop("Dataverse guestbook rejected '", fld, "' = '", val, "'. ",
			     .auth_advice(paste0("Set a valid value via yuri::authenticate(list(DATAVERSE = list(", fld, " = \"...\")))." )),
			     call. = FALSE)
		}
		stop("Dataverse guestbook: ", msg, call. = FALSE)
	}
	su <- j$data$signedUrl
	if (is.null(su) || !nzchar(su)) {
		stop("Dataverse did not return a signed download URL after guestbook submission")
	}
	.dataverse_http_get_to_file(su, dest, insecure, api_token, timeout = timeout)
	invisible(TRUE)
}


.dataverse_file_download_name <- function(frow) {
	for (col in c("originalFileName", "filename", "name", "label")) {
		if (col %in% names(frow)) {
			v <- as.character(frow[[col]])[1]
			if (!is.na(v) && nzchar(v)) return(basename(v))
		}
	}
	paste0("datafile_", frow$id[1])
}


.dataverse_try_access_bundle <- function(fu, dest, uu, guestbook_body, api_token = NULL, timeout = 90) {
	ok <- try(
		.dataverse_download_access_bundle(fu, dest, uu, guestbook_body, api_token = api_token, timeout = timeout),
		silent = TRUE
	)
	if (!inherits(ok, "try-error") && file.exists(dest) && isTRUE(file.info(dest)$size > 22)) {
		return(TRUE)
	}
	if (file.exists(dest)) unlink(dest)
	FALSE
}


.dataverse_download_each_file <- function(f, protocol, domain, path, uu, guestbook_body, api_token) {
	for (i in seq_len(nrow(f))) {
		nm <- .dataverse_file_download_name(f[i, , drop = FALSE])
		dest <- file.path(path, nm)
		fu <- paste0(protocol, domain, "/api/access/datafile/", f$id[i], "?format=original")
		.dataverse_download_access_bundle(fu, dest, uu, guestbook_body, api_token = api_token, timeout = 300)
	}
	invisible(TRUE)
}


.download_dataverse_files <- function(u, baseu, path, uname, domain, protocol, unzip, zipf, name_arg = NULL, email_arg = NULL, institute_arg = NULL, password_arg = NULL, keep_folders=TRUE, ignore=NULL) {
	pid <- unlist(strsplit(u, "\\?"))[2]
	# Some hosts (CIP) redirect to a page whose URL has no persistentId query.
	if (is.na(pid) || !grepl("persistentId=", pid, fixed=TRUE)) {
		pid <- paste0("persistentId=", yuri::simpleURI(uname, reverse=TRUE, warn=FALSE))
	}
	uu <- paste0(baseu, "/api/datasets/:persistentId?", pid)
	api_token <- .dataverse_resolve_api_token(password_arg)

	tmpf <- tempfile()
	on.exit(unlink(tmpf), add = TRUE)

	insecure_uu <- grepl("worldagroforestry", uu) || grepl("cirad.fr", uu) || grepl("cipotato", uu)
	js <- .dataverse_fetch_dataset_json(uu, tmpf, insecure_uu, api_token, domain)

	fjs <- js$data$latestVersion$files
	jsp <- jsonlite::toJSON(js, pretty=TRUE)
	writeLines(jsp, file.path(path, paste0(uname, ".json")))
	if (is.null(fjs)) {
		extra <- if (is.list(js) && !is.null(js$message)) paste0(" Server message: ", js$message) else ""
		stop(
			"Dataverse dataset metadata had no file list for ", pid,
			" (URL: ", uu, ").", extra,
			" Check that the URI is a dataset DOI (not a file-level ID).",
			call. = FALSE
		)
	}
	f <- if (is.null(fjs$dataFile)) fjs$datafile else fjs$dataFile
	if (is.null(f) || NROW(f) == 0L) {
		stop("no files!", call. = FALSE)
	}
	## `restricted` lives on each file row next to `dataFile`, not inside the nested dataFile table
	if (!is.null(fjs$restricted)) {
		nr <- NROW(f)
		rlen <- length(fjs$restricted)
		if (nr == rlen) {
			f$restricted <- fjs$restricted
		}
	}
	f$checksum <- NULL
	f$tabularTags <- NULL
	if (!is.null(f$categories)) {
		fc <- unlist(f$categories)
		if (!is.list(fc) && length(fc) == nrow(f)) {
			f$categories <- fc
		} else {
			f$categories <- NULL		
		}
	}
	fn <- file.path(path, paste0(uname, "_files.txt"))
	try(utils::write.csv(f, fn))
	rest <- f$restricted
	any_fjs_restricted <- FALSE
	if (!is.null(fjs$restricted)) {
		any_fjs_restricted <- isTRUE(any(as.logical(fjs$restricted), na.rm = TRUE))
	}
	if (!is.null(rest)) {
		rest_l <- as.logical(rest)
		rest_l[is.na(rest_l)] <- FALSE
		if (any(rest_l)) {
			f <- f[!rest_l, , drop = FALSE]
			if (nrow(f) == 0) {
				stop("access to these files is restricted on the Dataverse server (metadata field restricted=TRUE).\n",
				     .auth_advice("Provide a Dataverse API token via yuri::authenticate(list(DATAVERSE = list(token = \"...\")))\n(or set DATAVERSE_API_TOKEN / YURI_DATAVERSE_PASSWORD), or pass authentication = list(token = \"...\") to yuri::dataURI()."),
				     "\nIf the dataset also uses a guestbook, also supply DATAVERSE$answers if the server requires custom responses.",
				     call. = FALSE)
			}
			warning("access to some files is restricted", call. = FALSE)
		}
	}
	if (nrow(f) == 0) {
		stop("no files!", call. = FALSE)
	}
	drop <- FALSE
	for (col in intersect(c("filename", "originalFileName", "name", "label"), names(f))) {
		drop <- drop | .file_ignored(f[[col]], ignore)
	}
	if (any(drop)) {
		skipped <- unique(na.omit(as.character(f$filename[drop])))
		message("   ignoring ", paste(skipped, collapse = ", "))
		f <- f[!drop, , drop = FALSE]
	}
	if (nrow(f) == 0) {
		stop("no files!", call. = FALSE)
	}
	gb_id <- .dataverse_dataset_guestbook_id(js)
	guestbook_body <- NULL
	if (!is.null(gb_id)) {
		guestbook_body <- .dataverse_guestbook_response_body(gb_id, baseu, uu, name_arg = name_arg, email_arg = email_arg, institute_arg = institute_arg, api_token = api_token, any_restricted_files = any_fjs_restricted)
	}

	if (sum(f$originalFileSize, na.rm=TRUE) < 10000000) {
		files <- paste0(f$id, collapse = ",")
		fu <- paste0(protocol, domain, "/api/access/datafiles/", files, "?format=original")
		if (!.dataverse_try_access_bundle(fu, zipf, uu, guestbook_body, api_token = api_token)) {
			message("Dataverse zip download failed; fetching files individually")
			.dataverse_download_each_file(f, protocol, domain, path, uu, guestbook_body, api_token)
			zipf <- NULL
		}
	} else {
		f$originalFileSize[is.na(f$originalFileSize)] <- 10000
		i <- 1
		zipf <- NULL
		while(TRUE) {
			if (!is.null(f$originalFileSize)) {
				cs <- cumsum(f$originalFileSize)
			} else {
				cs <- cumsum(f$filesize)
			}
			k <- which (cs < 9000000)
			if (length(k) == 0) k <- 1
			files <- paste0(f$id[k], collapse = ",")
			fu <- paste0(protocol, domain, "/api/access/datafiles/", files, "?format=original")
			zipi <- file.path(path, paste0(uname, "_", i, ".zip"))
			if (.dataverse_try_access_bundle(fu, zipi, uu, guestbook_body, api_token = api_token)) {
				zipf <- c(zipf, zipi)
			} else {
				message("Dataverse zip download failed; fetching files individually")
				.dataverse_download_each_file(f[k, , drop = FALSE], protocol, domain, path, uu, guestbook_body, api_token)
			}
			f <- f[-k,]
			if (nrow(f) == 0) break
			i <- i + 1
		}
	}
	if (unzip) {
		junkpaths <- !isTRUE(keep_folders)
		if (length(zipf) > 0L) {
			ff <- .dataverse_unzip(zipf, path, junkpaths = junkpaths, ignore = ignore)
		}
		.dataverse_extract_archives(path, junkpaths = junkpaths, ignore = ignore)
	}

	writeOK(path, uu)
	list_files(path, TRUE)
}


.ckan_url_ok <- function(u) {
	# Some CKAN records store a bare filename as the resource URL
	# (e.g. "http://pests_and_diseases_m.csv"). Those are not downloads.
	if (length(u) != 1L || is.na(u) || !grepl("^https?://", u, ignore.case=TRUE)) return(FALSE)
	host <- sub("^https?://([^/:]+).*$", "\\1", u, ignore.case=TRUE)
	if (grepl("\\.(csv|xls|xlsx|pdf|zip|txt|doc|docx|rds|dta|sav|json)$", host, ignore.case=TRUE)) return(FALSE)
	grepl("\\.", host)
}


.download_ckan_files <- function(u, baseu, path, uname, unzip, overwrite=TRUE, keep_folders=TRUE, ignore=NULL) {
	pid <- unlist(strsplit(u, "dataset/"))[2]
	uu <- paste0(baseu, "/api/3/action/package_show?id=", pid)
	y <- httr::GET(uu)
	if (y$status_code != 200) {
		return(NULL)
	}
	
	ry <- httr::content(y, as="raw")
	meta <- rawToChar(ry)
	writeLines(meta, file.path(path, paste0(uname, ".json")))
	js <- jsonlite::fromJSON(meta)
	d <- js$result$resources
	done <- TRUE
	files <- ""[0]
	i <- duplicated(tolower(d$name))
	d$name[i] <- paste0(d$name[i], "_dup")
	i <- duplicated(tolower(d$name))
	d$name[i] <- paste0(d$name[i], "_2")
	
	for (i in 1:nrow(d)) {
#		u <- file.path(baseu, "dataset", d$package_id[i], "resource", d$id[i], "download", d$name[i])
#		#if (d$available[i] == "yes") { "active" ?
#		outf <- file.path(path, d$name[i])
		if (!is.null(d$url) && !is.na(d$url[i]) && nzchar(d$url[i])) {
			u <- d$url[i]
			outf <- file.path(path, basename(u))
		} else {
			u <- file.path(baseu, "dataset", d$package_id[i], "resource", d$id[i], "download", d$name[i])
			outf <- file.path(path, d$name[i])
		}
		#if (d$available[i] == "yes") { "active" ?
		if (!.ckan_url_ok(u)) next
		if (any(.file_ignored(c(d$name[i], basename(outf)), ignore))) next
		if ((!overwrite) & file.exists(outf)) next
		ok <- try(utils::download.file(u, outf, mode="wb", quiet=TRUE), silent=TRUE )
		if (inherits(ok, "try-error")) {
			print("cannot download")
			done <- FALSE
		} else {
			files <- c(files, outf)
		}
	}

	if (done) {
		if (unzip) {
			junkpaths <- !isTRUE(keep_folders)
			.dataverse_unzip(files, path, junkpaths = junkpaths, ignore = ignore)
			.dataverse_extract_archives(path, junkpaths = junkpaths, ignore = ignore)
		}
		writeOK(path, uu)
	}
	files
}


get_dryad_token <- function(username=NULL, password=NULL) {		
	dtok <- .yuri_environment$DRYAD$token
	if (!is.null(dtok)) {
		if (is.null(dtok$error)) {
			expires <- as.POSIXct(as.Date("1970-01-01"), tz="") + dtok$created_at + dtok$expires_in
			if (Sys.time() < expires) {
				return(dtok$access_token)
			}
		}
	}
	
	if (is.null(username) || is.null(password)) {
		if (is.null(.yuri_environment$DRYAD$username) || is.null(.yuri_environment$DRYAD$password)) {
			return(NULL)
		}
		username <- .yuri_environment$DRYAD$username
		password <- .yuri_environment$DRYAD$password
	}

	response <- httr::POST("https://datadryad.org/oauth/token",
		body = list(client_id=username, client_secret=password, grant_type="client_credentials"), encode="form")

	dtok <- httr::content(response)
	if (!is.null(dtok$error)) {
		stop(paste0("DRYAD: ", dtok$error_description), call.=FALSE)
	} 
	.yuri_environment$DRYAD$token <- dtok
	dtok$access_token
}



.download_dryad_files <- function(u, baseu, path, uname, unzip, username=NULL, password=NULL, keep_folders=TRUE, ignore=NULL){ 

	pid <- gsub(":", "%253A", gsub("/", "%252F", unlist(strsplit(u, "dataset/"))[2]))
	uu <- paste0(baseu, "/api/v2/datasets/", pid)
	y <- httr::GET(uu)
	if (y$status_code != 200) {
		return(NULL)
	}
  
	meta <- httr::content(y, as="raw")
	meta <- rawToChar(meta)
	writeLines(meta, file.path(path, paste0(uname, ".json")))
	js <- jsonlite::fromJSON(meta)
	#d <- js$id
	
	href <- paste0("https://datadryad.org", js[["_links"]][["stash:download"]]$href)	
	res <- httr::GET(href, httr::config(followlocation = TRUE))
	if (res$status_code %in% c(401, 403, 429)) {
		token <- yuri:::get_dryad_token(username, password)
		if (is.null(token)) {
			stop(paste0(
				"DRYAD download requires authentication (HTTP ", res$status_code, "). ",
				.auth_advice("Provide DRYAD credentials ('client ID' / 'Secret') via yuri::authenticate() or authentication = on yuri::dataURI().")
			), call.=FALSE)
		}
		res <- httr::GET(href, httr::add_headers(Authorization = paste("Bearer", token)), httr::config(followlocation = TRUE))
	}
	if (res$status_code != 200) {
		msg <- httr::content(res, as="raw")
		msg <- rawToChar(msg)	
		stop(paste0("cannot download ", uname, ".zip\nstatus code = ", res$status_code, ": ", msg), call.=FALSE)
	} else {
		outf <- file.path(path, paste0(uname, ".zip"))
		writeBin(httr::content(res, "raw"), outf)	
		if (unzip) {
			junkpaths <- !isTRUE(keep_folders)
			.safe_unzip(outf, exdir = file.path(path), junkpaths = junkpaths)
			## nested .rar / .7z / .tar / .gz inside the Dryad zip
			.dataverse_extract_archives(path, junkpaths = junkpaths, ignore = ignore)
		}
		writeOK(path, uu)
	}
	list_files(path, TRUE)
}

.download_zenodo_files <- function(u, path, uname, unzip, keep_folders=TRUE, ignore=NULL){
  
#	pid <- gsub("https://zenodo.org/records/", "", u)
#	uu <- paste0("zenodo.org/api/deposit/depositions/", pid, "/files")
	pid <- basename(u)
	uu <- paste0("https://zenodo.org/api/records/", pid)
	y <- httr::GET(uu)
	if (y$status_code != 200) {
		return(NULL)
	}
	ry <- httr::content(y, as="raw")
	meta <- rawToChar(ry)
	writeLines(meta, file.path(path, paste0(uname, ".json")))
	js <- jsonlite::fromJSON(meta)
	# d <- js$links$download
	d <- unlist(js$files$links)
	d <- gsub("/draft", "", d)
	done <- TRUE
	files <- ""[0]
	
	outz <- file.path(path, paste0(uname, ".zip"))
	#dir.create(file.path(path, uname))
	#outf <- file.path(path, uname)
	for (link in d) {
		outf <- file.path(path, basename(gsub("/content", "", link)))
		if (.file_ignored(outf, ignore)) next
		ok <- try(utils::download.file(link, outf, mode="wb", quiet=TRUE))
		if (inherits(ok, "try-error")) {
			message(paste("cannot download", uname))
			done <- FALSE
		} else {
			files <- c(files, outf)
		}
	}
	## utils::zip can fail if Sys.getenv("R_ZIPCMD", "zip") returns an empty string
	#utils::zip(outz, list.files(outf, full.names = TRUE), flags = "-q")
	#utils::unzip(outz, junkpaths = TRUE, exdir=path)
	#unlink(file.path(path, uname), recursive = TRUE, force = TRUE)
	

	if (done) {
		if (unzip) {
			junkpaths <- !isTRUE(keep_folders)
			.dataverse_unzip(files, path, junkpaths = junkpaths, ignore = ignore)
			.dataverse_extract_archives(path, junkpaths = junkpaths, ignore = ignore)
		}
		writeOK(path, uu)
	}
	list_files(path, TRUE)
}


download_size <- function(url) as.numeric(httr::HEAD(url)$headers[["content-length"]])

# Figshare ID from a resolved URL (article or collection); last path segment is the numeric id.
.figshare_id <- function(u) {
	m <- regmatches(u, regexpr("[0-9]+/?$", u))
	if (length(m) != 1L || !nzchar(m)) {
		return(basename(u))
	}
	sub("/$", "", m)
}

# Download files listed on one Figshare article JSON (parsed list/data.frame from /v2/articles/{id}).
.download_figshare_article_files <- function(js, path, uname, meta_txt = NULL, ignore = NULL) {
	this_url <- js$files$download_url
	if (is.null(this_url) || length(this_url) == 0L) {
		return(list(files = character(0), licenses = character(0), done = TRUE))
	}
	this_file <- file.path(path, js$files$name)
	lic <- if (!is.null(js$license$name)) js$license$name else NA_character_
	done <- TRUE
	files <- character(0)
	dir.create(file.path(path, "_more_metadata"), FALSE, FALSE)
	for (j in seq_along(this_file)) {
		if (.file_ignored(this_file[j], ignore)) next
		if (file.exists(this_file[j])) {
			files <- c(files, this_file[j])
			next
		}
		if (!is.null(meta_txt)) {
			writeLines(meta_txt, file.path(path, "_more_metadata", paste0(uname, "_", basename(this_file[j]), ".json")))
		}
		message(paste("   ", basename(this_file[j])))
		utils::flush.console()
		ok <- try(utils::download.file(this_url[j], this_file[j], mode = "wb", quiet = TRUE), silent = TRUE)
		if (inherits(ok, "try-error")) {
			message("   download failed")
			done <- FALSE
			if (file.exists(this_file[j])) file.remove(this_file[j])
		} else {
			files <- c(files, this_file[j])
		}
	}
	list(files = files, licenses = lic, done = done)
}


.download_figshare_files <- function(u, path, uname, unzip, keep_folders=TRUE, ignore=NULL){

	pid <- .figshare_id(u)
	is_article <- grepl("/articles?/", u, ignore.case = TRUE) ||
		grepl("m9\\.figshare\\.", u, ignore.case = TRUE)
	is_collection <- grepl("/collections?/", u, ignore.case = TRUE)

	# Prefer URL type; if ambiguous, try article then collection.
	try_article_first <- is_article || !is_collection
	article_uu <- paste0("https://api.figshare.com/v2/articles/", pid)
	collection_uu <- paste0("https://api.figshare.com/v2/collections/", pid)

	licenses <- character(0)
	files <- character(0)
	done <- TRUE
	api_uu <- NULL

	if (try_article_first) {
		y <- httr::GET(article_uu)
		if (y$status_code == 200) {
			api_uu <- article_uu
			meta <- rawToChar(httr::content(y, as = "raw"))
			writeLines(meta, file.path(path, paste0(uname, ".json")))
			js <- jsonlite::fromJSON(meta)
			res <- .download_figshare_article_files(js, path, uname, meta_txt = meta, ignore = ignore)
			files <- res$files
			licenses <- res$licenses
			done <- res$done
		}
	}

	if (is.null(api_uu)) {
		y <- httr::GET(collection_uu)
		if (y$status_code != 200) {
			stop(
				"Figshare download failed for id ", pid,
				": neither /v2/articles/ nor /v2/collections/ returned HTTP 200.",
				call. = FALSE
			)
		}
		api_uu <- collection_uu
		meta <- rawToChar(httr::content(y, as = "raw"))
		writeLines(meta, file.path(path, paste0(uname, ".json")))

		art_list_uu <- paste0(collection_uu, "/articles?page=1&page_size=100")
		y <- httr::GET(art_list_uu)
		if (y$status_code != 200) {
			stop("Figshare collection article list failed (HTTP ", y$status_code, ").", call. = FALSE)
		}
		m <- rawToChar(httr::content(y, as = "raw"))
		dir.create(file.path(path, "_more_metadata"), FALSE, FALSE)
		writeLines(m, file.path(path, "_more_metadata", paste0(uname, "_files.json")))

		js <- jsonlite::fromJSON(m)
		urls <- js$url_public_api
		if (length(urls) == 100) {
			message("Houston, we have a problem")
		}

		for (i in seq_along(urls)) {
			d <- httr::GET(urls[i])
			d_txt <- rawToChar(httr::content(d, as = "raw"))
			art <- jsonlite::fromJSON(d_txt)
			res <- .download_figshare_article_files(art, path, uname, meta_txt = d_txt, ignore = ignore)
			files <- c(files, res$files)
			licenses <- c(licenses, res$licenses)
			if (!isTRUE(res$done)) done <- FALSE
		}
	}

	writeLines(unique(na.omit(as.character(licenses))), file.path(path, "licenses.txt"))

	if (done) {
		if (unzip && length(files) > 0L) {
			junkpaths <- !isTRUE(keep_folders)
			i <- grepl("\\.zip$", files)
			if (any(i)) {
				message("   unzipping")
				.dataverse_unzip(files[i], path, junkpaths = junkpaths, ignore = ignore)
			}
			.dataverse_extract_archives(path, junkpaths = junkpaths, ignore = ignore)
		}
		writeOK(path, api_uu)
	}
	list_files(path, TRUE)
}


.download_rothamsted_files <- function(u, path, uname, unzip, keep_folders=TRUE, ignore=NULL) {

	uu <- gsub("dataset", "metadata", u)
	bn <- basename(u)
	uu <- gsub("01-", "", uu)
	uu <- paste0(uu, "/", bn, ".zip")
	
	zipf <- file.path(path, basename(uu))
	dir.create(path, showWarnings=FALSE)
	ok <- try(utils::download.file(uu, zipf, mode="wb", quiet=TRUE))
	if (inherits(ok, "try-error")) {
		print("cannot download ", uname)
		done <- FALSE
	} else { 
		done <- TRUE
		if (unzip) {
			junkpaths <- !isTRUE(keep_folders)
			.safe_unzip(zipf, junkpaths=junkpaths, exdir=path)
			.dataverse_extract_archives(path, junkpaths = junkpaths, ignore = ignore)
		}
		writeOK(path, uu)
	}	
	list_files(path, TRUE)
}


.getdomain <- function(x) strsplit(gsub("http://|https://|www\\.", "", x), "/")[[c(1, 1)]]
.getprotocol <- function(x) paste0(strsplit(x, "/")[[c(1, 1)]], "//")


http_address <- function(uri) {
	if (grepl("^doi:", uri)) {
		gsub("^doi:", "https://doi.org/", uri)
	} else if (grepl("^hdl:", uri)) {
		gsub("^hdl:", "https://hdl.handle.net/", uri)
	}
}


dataURI <- function(uri, path, cache=TRUE, unzip=TRUE, filter=TRUE, authentication=NULL, keep_folders=TRUE, ignore=NULL) {

	uname <- yuri::simpleURI(uri)	
	uri <- yuri::simpleURI(uname, reverse=TRUE, warn=FALSE)
	junkpaths <- !isTRUE(keep_folders)
	ignore <- unique(basename(as.character(ignore)))
	ignore <- ignore[!is.na(ignore) & nzchar(ignore)]
	if (length(ignore) == 0L) ignore <- NULL
	
	#uripath=TRUE
	#if (uripath) 
	path <- file.path(path, uname)
	
	if (!file.exists(file.path(path, "ok.txt"))) {
		cache <- FALSE
	}

	dir.create(path, FALSE, TRUE)
	if (!file.exists(path)) {
		stop(paste("cannot create path:", path))
	}
	
	if (cache && file.exists(file.path(path, "ok.txt"))) {
		if (unzip) {
			.dataverse_extract_archives(path, junkpaths = junkpaths, ignore = ignore)
		}
		ff <- list_files(path, TRUE)
		ff <- ff[!.file_ignored(ff, ignore)]
		if (filter) ff <- filter_files(ff)
		return(ff)
	}
	
	zipf <- file.path(path, paste0(uname, ".zip"))
	if (cache & file.exists(zipf)) {
		zipf <- list.files(path, paste0(uname, ".*zip$"), full.names=TRUE)		
		ff <- .dataverse_unzip(zipf, path, unzip, junkpaths = junkpaths, ignore = ignore)
		if (isTRUE(unzip)) {
			.dataverse_extract_archives(path, junkpaths = junkpaths, ignore = ignore)
		}
		ff <- list_files(path, TRUE)
		ff <- ff[!.file_ignored(ff, ignore)]
		if (filter) ff <- filter_files(ff)
		return(ff)
	}


	if (isTRUE(grepl("^hdl:11529", uri))) {
		# CIMMYT HDL expired 
		uri <- paste0("https://data.cimmyt.org/dataset.xhtml?persistentId=", uri)
	} else {
		uri <- yuri:::http_address(uri)
	}
	
	# temporary fix because WorldAgroFor https cert has expired
	httr::set_config(httr::config(ssl_verifypeer = 0L))

	# For CIRAD / figshare
	# if (grepl("18167|figshare", uri)) {
	if (isTRUE(grepl("figshare", uri))) {
		x <- .http_GET(uri, httr::add_headers("user-agent" = "Mozilla/5.0", "Cache-Control" = "no-cache"), insecure = TRUE)
	} else {
		x <- .http_GET(uri, insecure = TRUE)
	}

	if (!x$status_code %in% c(200, 202, 307)) {
		message(paste("Dataset or resource not reachable.\nStatus code: ", x$status_code))
		return()
	}
	u <- x$url
	domain <- yuri:::.getdomain(u)
	if (domain %in% c("doi.org", "dx.doi.org", "hdl.handle.net")) {
		stop("URI did not resolve to a repository host (still on ", domain, "): ", uri, call. = FALSE)
	}
	protocol <- yuri:::.getprotocol(u)
	baseu <- paste0(protocol, domain)
	
	if (grepl("/stash/|datadryad", u)) {
		auth <- .auth_for_service(authentication, "DRYAD")
		ff <- .download_dryad_files(u, baseu, path, uname, unzip,
			username = .auth_field(auth, "username", "client_id"),
			password = .auth_field(auth, "password", "client_secret", "secret"),
			keep_folders = keep_folders, ignore = ignore)
	} else if (grepl("rothamsted", u)) {
		ff <- .download_rothamsted_files(u, path, uname, unzip, keep_folders = keep_folders, ignore = ignore)
	} else if (grepl("figshare", u)) {
		# Figshare dataset pages are /articles/dataset/<title>/<id>. hence needs to be checked before CKAN 
		ff <- .download_figshare_files(u, path, uname, unzip, keep_folders = keep_folders, ignore = ignore)
	} else if (grepl("zenodo", u)) {
		ff <- .download_zenodo_files(u, path, uname, unzip, keep_folders = keep_folders, ignore = ignore)
	} else if (grepl("/dataset/", u)) {	
		ff <- .download_ckan_files(u, baseu, path, uname, unzip, keep_folders = keep_folders, ignore = ignore)
	} else {
		auth <- .auth_for_service(authentication, "DATAVERSE")
		ff <- .download_dataverse_files(u, baseu, path, uname, domain, protocol, unzip, zipf,
			name_arg = .auth_field(auth, "name", "username"),
			email_arg = .auth_field(auth, "email"),
			institute_arg = .auth_field(auth, "institution", "institute"),
			password_arg = .auth_field(auth, "token", "api_token", "password"),
			keep_folders = keep_folders, ignore = ignore)
	}
	# 
	if (!is.null(ff)) ff <- ff[!.file_ignored(ff, ignore)]
	if (filter) {
		filter_files(ff)
	} else {
		ff
	}
}


# uri <- "doi:10.5061/dryad.pj76g30"
# path <- getwd()
# group <- "fertilizer"
# ff <- get_data(uri, path, group)


