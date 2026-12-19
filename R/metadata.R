

read_metadata <- function(uri, path) {
	if (is.null(path)) {
		path <- file.path(tempdir(), "carob")
	}
	dataset_id <- yuri::simpleURI(uri)
	jf1 <- file.path(path, dataset_id, paste0(dataset_id, ".json"))
	if (file.exists(jf1)) {
		return(jsonlite::fromJSON(readLines(jf1)))
	} 
	jf2 <- file.path(path, "datapackage.json")
	if (file.exists(jf2)) {
		return(jsonlite::fromJSON(readLines(jf2, warn=FALSE)))
	}
	stop(paste("cannot find:\n", jf1, "\nor\n", jf2))
}


setv <- function(x) {
	ifelse(is.null(x), as.character(NA), trimws(as.character(x)))
}

setp <- function(x) {
	if (is.null(x)) return(as.character(NA))
	paste(na.omit(trimws(x)), collapse="; ")
}

fix_authors <- function(x) {
	x <- x[!is.na(x)]
	x <- x[x != ""]
	x <- gsub("^Dr\\.|^Prof\\.", "", x)
	unique(trimws(x))
}


clean_orcid <- function(x) {
	if (is.null(x) || length(x) == 0) return(character(0))
	x <- trimws(as.character(x))
	x <- sub("^https?://(www\\.)?orcid\\.org/", "", x, ignore.case = TRUE)
	x <- sub("^orcid:\\s*", "", x, ignore.case = TRUE)
	x <- toupper(trimws(x))
	ok <- !is.na(x) & grepl("^[0-9]{4}-[0-9]{4}-[0-9]{4}-[0-9]{3}[0-9X]$", x)
	x[!ok] <- NA_character_
	x
}


# Pair author names with emails and ORCIDs (same length/order). Empty/missing
# entries become NA; duplicate names keep the first occurrence.
# CKAN/IITA placeholders (e.g. "Not applicable") are dropped from author names.
align_authors <- function(names, emails = NULL, orcids = NULL) {
	names <- as.character(unlist(names, use.names = FALSE))
	n <- length(names)
	pad <- function(v) {
		if (is.null(v)) return(rep(NA_character_, n))
		v <- as.character(unlist(v, use.names = FALSE))
		if (length(v) < n) v <- c(v, rep(NA_character_, n - length(v)))
		v[seq_len(n)]
	}
	emails <- pad(emails)
	orcids <- clean_orcid(pad(orcids))
	names <- trimws(gsub("^Dr\\.|^Prof\\.", "", names))
	emails <- trimws(emails)
	placeholder <- c("na", "null", "none", "not applicable", "n/a")
	emails[!nzchar(emails) | tolower(emails) %in% placeholder] <- NA_character_
	keep <- !is.na(names) & nzchar(names) & !(tolower(names) %in% placeholder)
	names <- names[keep]
	emails <- emails[keep]
	orcids <- orcids[keep]
	i <- !duplicated(names)
	list(names = names[i], emails = emails[i], orcids = orcids[i])
}


# Like setp, but keep a slot per author so emails stay aligned with names.
# Missing emails are recorded as "NA" (not dropped).
setp_emails <- function(x) {
	if (is.null(x) || length(x) == 0) return(as.character(NA))
	x <- as.character(x)
	x[is.na(x) | !nzchar(x)] <- "NA"
	if (all(x == "NA")) return(as.character(NA))
	paste(x, collapse = "; ")
}


cleaner <- function(x) {
	b <- "Ab1Ba2Ab3"
	x <- gsub("\u201C|\u201D|\u2018|\u2019", "'", x)
	x <- gsub("\n\n|<br><br>|</br></br>|\r\n\r\n", b, x)
	x <- gsub("\n|\r", " ", x)
#	x <- gsub("<br>|</br>|<sub>|</sub>|<em>|</em>|<i>|</i>|<b>|</b>|<div>|</div>|</p>|<p>|</h.>|<h.>|</a>", "", x)
#	x <- gsub('<a href=".*?">', "", x)
#	x <- gsub("<p.*?>", "", x)
#	x <- trimws(gsub('<span lan g=\"EN-US\">|</span>', "", x))
	x <- gsub("<.*?>", "", x)
	x <- gsub(paste0("(", b, ")+"), b, x)
	x <- gsub(b, "\n\n", gsub(paste0(b, "$"), "", x))
	trimws(x)
}

meta_dataverse <- function(x) {
	lic <- get_license(x)

	vers <- x$data$latestVersion$versionNumber 
	if (!is.null(vers)) {
		minor <- x$data$latestVersion$versionMinorNumber 
		if (!is.null(minor)) {
			vers <- paste0(vers, ".", minor)
		}
	} 

	i<- which(x$data$latestVersion$metadataBlocks$citation$fields$typeName == "title")
	if (length(i) > 0) {
		titl <- trimws(x$data$latestVersion$metadataBlocks$citation$fields$value[[i]])
	} else {
		titl <- as.character(NA)
	}

	i <- which(x$data$latestVersion$metadataBlocks$citation$fields$typeName == "dsDescription")
	if (length(i) > 0) {
		desc <- x$data$latestVersion$metadataBlocks$citation$fields$value[[i]][[1]]$value
		if (length(desc) > 1) desc <- paste(desc, collapse="\n\n")
	} else {
		desc <- as.character(NA)
	}

	i <- which(x$data$latestVersion$metadataBlocks$citation$fields$typeName == "author")
	if (length(i) > 0) {
		av <- x$data$latestVersion$metadataBlocks$citation$fields$value[[i]]
		eml <- if (!is.null(av$authorEmail)) av$authorEmail$value else NULL
		orc <- NULL
		if (!is.null(av$authorIdentifier)) {
			orc <- av$authorIdentifier$value
			if (!is.null(av$authorIdentifierScheme)) {
				sch <- toupper(trimws(as.character(av$authorIdentifierScheme$value)))
				orc[!is.na(sch) & nzchar(sch) & sch != "ORCID"] <- NA_character_
			}
		}
		aa <- align_authors(av$authorName$value, eml, orc)
		aut <- aa$names
		aem <- aa$emails
		aor <- aa$orcids
		aff <- na.omit(unique(av$authorAffiliation$value))
		# "producer"
	} else {
		aff <- aut <- aem <- aor <- as.character(NA)
	}
	
	if (is.null(aff) || isTRUE(is.na(aff))) {
		i <- which(x$data$latestVersion$metadataBlocks$citation$fields$typeName == "producer")
		if (length(i) > 0) {
			aff <- x$data$latestVersion$metadataBlocks$citation$fields$value[[i]]$producerName$value
			aff <- unique(aff)
		}
	}

	doi <- as.character(NA)
	i <- which(x$data$latestVersion$metadataBlocks$citation$fields$typeName == "publication")
	if (length(i) > 0) {
		d <- x$data$latestVersion$metadataBlocks$citation$fields$value[[i]]
		i <- which(d$publicationRelationType$value == "Cites")
		d <- d[-i, ]
		d <- grep("doi|hdl", d, value=TRUE)
		if (length(d) > 0) {
			doi <- sapply(d, yuri::simpleURI)	
		}
	}
	
	design <- as.character(NA)
	d <- x$data$latestVersion$metadataBlocks$socialscience$fields
	if (is.data.frame(d)) {
		flds <- c("typeName", "value")
		if (all(flds %in% names(d))) {
			design <- paste0(apply(d[,flds], 1, \(x) paste0(x[1], ": ", x[2])), collapse="; ")
		}
	}

	data.frame(
		license = lic,
		title = titl,
		authors = setp(aut),
		authors_email = setp_emails(aem),
		authors_orcid = setp_emails(aor),
		publication = setp(doi),
		date_published = setv(x$data$publicationDate),
		data_organization = setp(aff),
		publisher = setv(x$data$publisher),
		version = setv(vers),
		description = cleaner(desc),
		design = design
	)
}


meta_CKAN <- function(x) {

	r <- x$result
	aut <- as.character(unlist(r$creator, use.names = FALSE))
	aem <- as.character(unlist(r$creator_email, use.names = FALSE))
	aor <- rep(NA_character_, length(aut))
	if (!is.null(r$creator_id)) {
		cid <- as.character(unlist(r$creator_id, use.names = FALSE))
		ctype <- if (!is.null(r$creatorid_type)) toupper(trimws(as.character(unlist(r$creatorid_type, use.names = FALSE)))) else rep("ORCID", length(cid))
		cid[!is.na(ctype) & nzchar(ctype) & ctype != "ORCID"] <- NA_character_
		if (length(cid) >= 1) aor[seq_len(min(length(aor), length(cid)))] <- cid[seq_len(min(length(aor), length(cid)))]
	}

	# Append contributor_person entries; placeholders dropped in align_authors().
	pkeys <- grep("^contributor_person$|^contributor_person_[0-9]+$", names(r), value=TRUE)
	if (length(pkeys) > 0) {
		pkeys <- pkeys[gtools::mixedorder(pkeys)]
		persons <- unlist(r[pkeys], use.names=FALSE)
		ekeys <- ifelse(pkeys == "contributor_person",
			"contributor_person_1_email", paste0(pkeys, "_email"))
		pemails <- vapply(ekeys, \(k) {
			v <- r[[k]]
			if (is.null(v) || length(v) == 0) NA_character_ else as.character(v)[1]
		}, character(1), USE.NAMES=FALSE)
		aut <- c(aut, persons)
		aem <- c(aem, pemails)
		aor <- c(aor, rep(NA_character_, length(persons)))
	}
	aa <- align_authors(aut, aem, aor)
	aut <- aa$names
	aem <- aa$emails
	aor <- aa$orcids

	i <- grep("contributor_projectlead_institute", names(r))
	aff1 <- unique(unlist(r[i]))
	i <- grep("contributor.*affiliation", names(r))
	aff <- unique(c(aff1, unlist(r[i])))
	aff <- trimws(aff[!grepl("Not Applicable", aff, ignore.case=TRUE)])
	aff <- aff[aff != ""]
	if (length(aff) == 0) aff <- NULL
	

	v <- x$data$latestVersion$versionNumber
	minor <- x$data$latestVersion$versionMinorNumber
	if (!is.null(minor)) {
		v <- paste0(v, ".", minor)
	}

	data.frame(
		license = get_license(x),
		title = setv(r$title),
		authors = setp(aut),
		authors_email = setp_emails(aem),
		authors_orcid = setp_emails(aor),
		publication = as.character(NA),
		date_published = setv(r$creation_date),
		data_organization = setp(aff),
		publisher = setv(r$publisher),
		version = setv(v),
		description = setv(r$notes),
		design = as.character(NA)
	)
}



meta_zenodo <- function(x) {
	creators <- x$metadata$creators
	eml <- if (!is.null(creators$email)) creators$email else NULL
	orc <- if (!is.null(creators$orcid)) creators$orcid else NULL
	aa <- align_authors(creators$name, eml, orc)
	aff <- if (is.null(creators) || is.null(creators$affiliation)) {
		NULL
	} else {
		unique(as.character(creators$affiliation))
	}
	data.frame(
		license = get_license(x),
		title = setv(x$metadata$title),
		authors = setp(aa$names),
		authors_email = setp_emails(aa$emails),
		authors_orcid = setp_emails(aa$orcids),
		publication = as.character(NA),
		date_published = setv(x$metadata$publication_date),
		data_organization = setp(aff),
		publisher = "zenodo.org",
		version = setv(x$revision),
		description = cleaner(setv(x$metadata$description)),
		design = as.character(NA)
	)
}



meta_dryad <- function(x) {
	aut <- x$authors
	eml <- NULL
	orc <- NULL
	if (!is.null(aut)) {
		eml <- aut$email
		orc <- aut$orcid
		aut <- paste0(aut$lastName, ", ", aut$firstName)
	}
	aa <- align_authors(aut, eml, orc)
	pub <- x$relatedWorks
	if (NROW(pub) > 0) {
		doipub <- pub[pub$identifierType == "DOI", ]
		if (nrow(doipub) > 0) {
			pub <- sapply(doipub$identifier, \(i) simpleURI(simpleURI(i, warn=FALSE), reverse=TRUE, warn=FALSE))
			pub <- paste0(pub, collapse="; ")
		} else {
			pub <- paste0(pub$identifier, collapse="; ")		
		}
	} else {
		pub <- as.character(NA)
	}
	data.frame(
		license = get_license(x),
		title = cleaner(setv(x$title)),
		authors = setp(aa$names),
		authors_email = setp_emails(aa$emails),
		authors_orcid = setp_emails(aa$orcids),
		publication = pub,
		date_published = setv(x$publicationDate),
		data_organization = setp(unique(x$authors$affiliation)),
		publisher = "dryad.org",
		version = setv(x$versionNumber),
		description = cleaner(setv(x$abstract)),
		design = cleaner(setv(x$methods))
	)
	
}


meta_figshare <- function(x, path) {

	flics <- file.path(path, "licenses.txt")
	if (file.exists(flics)) {
		licenses <- setp(readLines(flics))
	} else {
		licenses <- as.character(NA)
	}

	aut <- x$authors$full_name
	eml <- if (!is.null(x$authors$email)) x$authors$email else NULL
	orc <- if (!is.null(x$authors$orcid_id)) x$authors$orcid_id else NULL
	aa <- align_authors(aut, eml, orc)

	data.frame(
		license = licenses,
		title = setv(x$title),
		authors = setp(aa$names),
		authors_email = setp_emails(aa$emails),
		authors_orcid = setp_emails(aa$orcids),
		publication = setp(x$references),
		date_published = setv(x$modified_date),  # created_date
		data_organization = setp(unique(x$institution_id)),
		publisher = "figshare.com",
		version = setv(x$version),
		description = cleaner(setv(x$description)),
		design = as.character(NA)
	)
}


get_type <- function(x) {
	nms <- names(x)
	if (all(c("status", "data") %in% nms)) return("dataverse")
	if (all(c("help", "success", "result") %in% nms)) return("CKAN")
	if ("_links" %in% nms) return("dryad")
	if (all(c("created", "doi") %in% nms)) return("zenodo")
	if (grepl("figshare", paste(c(x$url, x$url_public_html), collapse = " "))) return("figshare") 
	"other"
}


get_citation <- function(m, uri) {
	titl <- gsub("\\.\\.$", ".", paste0(m$title, "."))
	year <- substr(m$date_published, 1, 4)
	if (is.na(year)) year <- "????"
	v <- ifelse(is.na(m$version), "Not versioned. ", paste0("Version ", m$version, ". "))
	pb <- ifelse(is.na(m$publisher), "", paste0(m$publisher, ". "))
	cit <- paste0(m$authors, " (", year, "). ", titl, " ", pb, v, uri)
	gsub("\\. \\.|\\.\\.", ". ", cit)
}


extract_metadata <- function(uri, path) {

	dataset_id <- simpleURI(uri)
	uri <- simpleURI(dataset_id, reverse=TRUE, warn=FALSE)

	js <- read_metadata(uri, path)
	type <- get_type(js)
	if (type == "dataverse") {
		m <- meta_dataverse(js)
	} else if (type == "CKAN") {
		m <- meta_CKAN(js)
	} else if (type == "dryad") {
		m <- meta_dryad(js)
	} else if (type == "zenodo") {
		m <- meta_zenodo(js)
	} else if (type == "figshare") {
		m <- meta_figshare(js, file.path(path, dataset_id))
	} else {
		m <- meta_mix(js, uri)
	}


	data.frame(
		uri = uri,
		dataset_id = dataset_id,
		data_citation = get_citation(m, uri),
		m
	)
}

