
get_version <- function(x) {
	v <- x$data$latestVersion$versionNumber 
	if (!is.null(v)) {
		minor <- x$data$latestVersion$versionMinorNumber 
		if (!is.null(minor)) {
			v <- paste0(v, ".", minor)
		}
	} else {
		# only one could be not NULL
		v <- c(x$versionNumber, x$revision, x$result$version)
	}
	if (is.null(v)) {
		v <- as.character(NA)
	}
	v
}


get_license <- function(x) {

	if (!is.null(x$metadata$license$id)) { # Zenodo
		return(toupper(x$metadata$license$id))
	}

	if (!is.null(x$licenses$name)) { # Rothamsted
		return(x$licenses$name)
	}
  
	if (!is.null(x$license)) { # Dryad / Figshare
		lic <- x$license
		if (is.list(lic)) {
			if (!is.null(lic$name)) {
				lic <- lic$name
			} else if (!is.null(lic$id)) {
				lic <- lic$id
			} else if (!is.null(lic$url)) {
				lic <- lic$url
			} else if (!is.null(lic$uri)) {
				lic <- lic$uri
			}
		}
		lic <- as.character(lic)[1]
		if (!is.na(lic) && grepl("^https?://", lic, ignore.case=TRUE)) {
			u <- sub("^https?://(www\\.)?", "", lic, ignore.case=TRUE)
			u <- sub("/(deed|legalcode)(\\.[a-zA-Z_-]+)?/?$", "", u, ignore.case=TRUE)
			u <- sub("/+$", "", u)
			if (grepl("^creativecommons\\.org/publicdomain/zero", u, ignore.case=TRUE)) {
				lic <- sub("^creativecommons\\.org/publicdomain/zero", "CC0", u, ignore.case=TRUE)
				lic <- toupper(gsub("/", "-", lic))
			} else if (grepl("^creativecommons\\.org/licenses/", u, ignore.case=TRUE)) {
				lic <- sub("^creativecommons\\.org/licenses", "CC", u, ignore.case=TRUE)
				lic <- toupper(gsub("/", "-", lic))
			} else if (grepl("^licensebuttons\\.net/l/", u, ignore.case=TRUE)) {
				lic <- sub("^licensebuttons\\.net/l", "CC", u, ignore.case=TRUE)
				lic <- sub("/88x31\\.png$", "", lic, ignore.case=TRUE)
				lic <- toupper(gsub("/", "-", lic))
			} else {
				lic <- gsub("\\.html$", "", basename(u))
			}
		}
		return(lic)
	}

	lic <- x$data$latestVersion$license
	trms <- x$data$latestVersion$termsOfUse
	if (is.null(trms)) trms <- x$license
	if (isTRUE(grepl("This dataset is made available without information", trms))) {
		return("not specified")
	}
	
#Creative Commons Attribution 4.0 
	
	if ((is.null(lic) || (lic[1] == "NONE")) && (!is.null(trms))) {
		trm <- strsplit(trms, '\"')[[1]]
		g <- grep("/creativecommons.org/|/licensebuttons.net", tolower(trm), value=TRUE)
		if (length(g) == 0) {
			g <- grep("Creative Commons", trm, value=TRUE, ignore.case=TRUE)
			if (length(g) == 0) {
				g <- grep("by-nc-nd", trm, value=TRUE, ignore.case=TRUE)
				if (length(g) > 0) {
					return("CC-BY-NC-ND")
				}
				g <- grep("by-nc-sa", trm, value=TRUE, ignore.case=TRUE)
				if (length(g) > 0) {
					return("CC-BY-NC-SA")
				}
				if (grepl("CIMMYT|CSISA", trms)) {
					return("CIMMYT license")
				}
			}
			if (grepl("by.4.0|CC-BY-4.0|", trms, ignore.case=TRUE)) {
				return("CC-BY-4.0")
			}
			if (grepl("CC0-1.0", trm, ignore.case=TRUE)) {
				return("CC0-1.0")
			}
  			gg <- unlist(regmatches(g, gregexpr('Creative (.+?) license', g, ignore.case=TRUE)))
			if (any(tolower(gg) == "creative commons attribution 4.0 international license")) {
				gg <- "CC-BY-4.0"
			} 
			return(	gsub("-DEED.AST", "", gg[1]) )
		} else {
			trm <- g[1]
			trm <- gsub("http://", "", trm)
			trm <- gsub("https://", "", trm)
			trm <- gsub("creativecommons.org/licenses", "CC", trm)
			trm <- gsub("licensebuttons.net/l", "CC", trm)
			trm <- gsub("creativecommons.org/publicdomain/zero", "CC0", trm)	
			trm <- gsub("/88x31.png", "", trm)
			trm <- gsub("/", "-", trm)
			trm <- toupper(gsub("-$", "", trm))
			trm <- toupper(trm)
			trm <- gsub(" ", "-", trm)			
		} 
		if (nchar(trm) > 0) {
			if (is.null(lic) || (lic == "NONE")) {
				lic <- trm	
			} else {
				lic <- paste0(lic, "; ", trm)
			}
		}
	} else if (is.null(lic)) { #ckan
		lic <- x$result$license_id 	
		if (is.null(lic)) lic <- "?"
		lic <- toupper(lic)
	}
	
	if (is.list(lic)) {
		lic <- lapply(lic, function(x) gsub(" ", "-", gsub("CC-ZERO", "CC-0", x)))
		if ((length(lic) > 1) && ("name" %in% names(lic))) {
			lic <- lic$name
		}
	} else {
		lic <- gsub(" ", "-", gsub("CC-ZERO", "CC0", lic))
	}
	if (is.null(lic)) lic <- "unknown"
	
	gsub("-DEED.AST", "", lic)
}


get_title <- function(x) {
	i <- which(x$data$latestVersion$metadataBlocks$citation$fields$typeName == "title")
	out <- NULL
	if (length(i) > 0) {
		out <- x$data$latestVersion$metadataBlocks$citation$fields$value[[i]]
	} else  {
		# ckan, zenodo, dryad/Rothamsted
		out <- c(x$result$title, x$metadata$title, x$title)[1]
	}
	if (is.null(out)) {
		as.character(NA)
	} else {
		out
	}
}



get_description <- function(x) {
	i <- which(x$data$latestVersion$metadataBlocks$citation$fields$typeName == "dsDescription")
	out <- NULL
	if (length(i) > 0) {
		out <- x$data$latestVersion$metadataBlocks$citation$fields$value[[i]][[1]]$value
		if (length(out) > 1) out <- paste(out, collapse="\n\n")
	}
	if (is.null(out)) {
		#ckan, zenodo, Rothamsted, dryad
		out <- c(x$result$notes, x$metadata$description, x$description, x$abstract)
	}
	if (is.null(out)) {
		return(as.character(NA))
	}	
	out <- gsub("\u201C|\u201D|\u2018|\u2019", "'", out)
	out <- gsub("<p>|</p>|\r\n$|\n$", "", out)
	gsub('<span lang=\"EN-US\">|</span>', "", out)
}


get_protocol <- function(x) {
	out <- x$methods 
	if (is.null(out)) return(NA)
	
	out <- gsub("\u201C|\u201D|\u2018|\u2019", "'", out)
	out <- gsub("<p>|</p>|\r\n$|\n$", "", out)
	gsub('<span lang=\"EN-US\">|</span>', "", out)
}


get_authors <- function(x) {

	anames <- NULL
	emails <- NULL
	orcids <- NULL
	i <- which(x$data$latestVersion$metadataBlocks$citation$fields$typeName == "author")
	if (length(i) > 0) {
		av <- x$data$latestVersion$metadataBlocks$citation$fields$value[[i]]
		anames <- av$authorName$value
		if (!is.null(av$authorEmail)) emails <- av$authorEmail$value
		if (!is.null(av$authorIdentifier)) {
			orcids <- av$authorIdentifier$value
			if (!is.null(av$authorIdentifierScheme)) {
				sch <- toupper(trimws(as.character(av$authorIdentifierScheme$value)))
				orcids[!is.na(sch) & nzchar(sch) & sch != "ORCID"] <- NA_character_
			}
		}
	}
	if (is.null(anames)) {
		r <- x$result
		if (!is.null(r)) {
			aut <- as.character(unlist(r$creator, use.names = FALSE))
			aem <- as.character(unlist(r$creator_email, use.names = FALSE))
			aor <- rep(NA_character_, length(aut))
			if (!is.null(r$creator_id)) {
				cid <- as.character(unlist(r$creator_id, use.names = FALSE))
				ctype <- if (!is.null(r$creatorid_type)) toupper(trimws(as.character(unlist(r$creatorid_type, use.names = FALSE)))) else rep("ORCID", length(cid))
				cid[!is.na(ctype) & nzchar(ctype) & ctype != "ORCID"] <- NA_character_
				if (length(cid) >= 1) aor[seq_len(min(length(aor), length(cid)))] <- cid[seq_len(min(length(aor), length(cid)))]
			}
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
				anames <- c(aut, persons)
				emails <- c(aem, pemails)
				orcids <- c(aor, rep(NA_character_, length(persons)))
			} else {
				anames <- aut
				emails <- aem
				orcids <- aor
			}
		}
	}
	#zenodo, Rothamsted
	if (is.null(anames)) {
		creators <- x$metadata$creators
		if (!is.null(creators)) {
			anames <- creators$name
			if (!is.null(creators$email)) emails <- creators$email
			if (!is.null(creators$orcid)) orcids <- creators$orcid
		}
		if (!is.null(x$contributors)) {
			ct <- x$contributors
			cn <- if (!is.null(ct$title)) ct$title else ct$name
			ce <- if (!is.null(ct$email)) ct$email else NULL
			co <- if (!is.null(ct$orcid)) ct$orcid else rep(NA_character_, length(cn))
			anames <- c(anames, cn)
			emails <- c(emails, ce)
			orcids <- c(orcids, co)
		}
	}
	#dryad / figshare
	if (is.null(anames)) {
		aut <- x$authors
		if (!is.null(aut)) {
			if (!is.null(aut$lastName)) {
				anames <- paste0(aut$lastName, ", ", aut$firstName)
			} else if (!is.null(aut$full_name)) {
				anames <- aut$full_name
			} else {
				anames <- aut
			}
			if (!is.null(aut$email)) emails <- aut$email
			if (!is.null(aut$orcid)) orcids <- aut$orcid
			else if (!is.null(aut$orcid_id)) orcids <- aut$orcid_id
		}
	}
	if (is.null(anames)) {
		return(list(names = as.character(NA), emails = as.character(NA), orcids = as.character(NA)))
	}
	align_authors(anames, emails, orcids)
}

get_publisher <- function(x) {
	pub <- c(x$data$publisher, x$result$publisher) 
	if (!is.null(pub)) return(pub)
	if (grepl("drayd", x$sharingLink)) {
		return("datadryad.org")
	}
	if (grepl("zenodo", x$links$self)) {
		return("zenodo.org")
	}
	NA
}



meta_mix <- function(js, uri) {
	
	lic <- get_license(js)
	if (is.null(lic)) {
		warning("no license found")
		lic <- as.character(NA)
	}

	authors <- get_authors(js)
	authors_str <- setp(authors$names)
	emails_str <- setp_emails(authors$emails)
	orcids_str <- setp_emails(authors$orcids)
	titl <- gsub("\\.\\.$", ".", paste0(get_title(js), "."))

	pubdate <- c(js$data$publicationDate, js$result$creation_date, js$publicationDate, js$metadata$publication_date)
	if (is.null(pubdate)) pubdate <- "????-??-??"
	year <- substr(pubdate, 1, 4)

	v <- get_version(js)
	if (!is.null(v) && (!is.na(v))) {
		vv <- paste0("Version ", v, ". ")
	} else {
		vv <- "Not versioned. "
	}
	
	
	pb <- pub <- get_publisher(js)
	i <- is.na(pb)
	pb[i] <- ""
	if (any(!i)) pb[!i] <- paste(pb[!i], ". ")
	cit <- paste0(authors_str, " (", year, "). ", titl, " ", pb, vv, uri)
	cit <- gsub("\\. \\.", ". ", cit)

	data.frame(
		uri = uri,
		dataset_id = yuri::simpleURI(uri),
		license = lic,
		title = titl,
		authors = authors_str,
		authors_email = emails_str,
		authors_orcid = orcids_str,
		data_published = pubdate,
		data_publisher = pub,
		version = v,
		description = get_description(js),
		design = get_protocol(js),
		data_citation = cit
	)
}

