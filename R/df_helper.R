
scrub <- function(x, pattern, replacement="", ...) {
	gsub(pattern, replacement, x, ...)
}

normalize_names <- function(x) {
	tolower(x) |>
	# remove all parenthesized contents
	scrub(" ?\\([^)]*\\)", "") |>
	scrub(" ?\\{[^}]*\\}", "") |>
	scrub(" ?\\[[^\\]]*\\]", "") |>
	# remove special characters
	scrub("[`~!@$^*<>?]", "") |>
	# replace spaces and some special characters with underscores
	scrub("[ \n-/\\:;,]", "_") |>
	# replace repeated underscores
	scrub("__+", "_") |>
	# remove trailling underscores
	scrub("_$", "") |>
	# replace special characters with words
	scrub("%", "pct") |>
	scrub("&", "and") |>
	scrub("#", "n") |>
	scrub("=", "eq") |>
	scrub(">", "gt") |>
	scrub("<", "lt") |>
	scrub("\u2264", "le") |>
	scrub("\u2265", "ge") |>
	abbreviate_terms() |>
	prioritize_word("date")
}

normalize_df_field_names <- function(d) {
	stopifnot(is.data.frame(d) || is.matrix(d));
	colnames(d) <- normalize_field_names(colnames(d));
	d
}

rename_df_field <- function(d, from, to) {
	i <- match(from, colnames(d));
	if (length(i) == 1) {
		colnames(d)[i] <- to;
	} else if (length(i) == 0) {
		stop("Field name cannot be found");
	} else {
		stop("Field name is not unique");
	}
	d
}

remove_df_field <- function(d, name) {
	i <- match(name, colnames(d));
	if (length(i) > 0) {
		d[, -i]
	} else {
		stop("field name ", name, " is not found");
	}
}


is_na_field <- function(x) {
	all(is.na(x)) && is.logical(x)
}

convert_df_na_fields_to_type <- function(d, type="character") {
	for (j in 1:ncol(d)) {
		if (is_na_field(d[, j])) {
			d[, j] <- as(d[, j], type);
		}
	}
	d
}

# field names should already be normalized
abbreviate_terms <- function(x) {
	x |>
	scrub("number", "n") |>
	scrub("diagnosis", "dx") |>
	scrub("history", "hx") |>
	scrub("surgery", "sx") |>
	scrub("biopsy", "bx") |>
	scrub("resection", "sx") |>
	scrub("resxn", "sx") |>
	scrub("treatment", "tx") |>
	scrub("therapy", "tx") |>
	scrub("chemotherapy", "ct") |>
	scrub("chemo", "ct") |>
	scrub("primary_tumor", "primary") |>
	scrub("metastasis", "met") |>
	scrub("metastases", "met") |>
	scrub("metastatic", "met") |>
	scrub("progression_free_survival", "pfs") |>
	scrub("progression", "pd") |>
	scrub("brain_met", "bm")
}

# move word to the front if it appears at the end
prioritize_word <- function(x, word) {
	gsub(sprintf("(.+)_(%ss?)$", word), "\\2_of_\\1", x)
}

normalize_empty<- function(x) {
	x[x == ""] <- NA
	x
}


censor_survival <- function(x, max.time) {
  idx <- x$os_year > max.time;
  x$os_years[idx] <- max.time;
  x$death[idx] <- 0;
  x
}

remove_rare_levels <- function(x, n) {
  d <- table(x);
  factor(x, levels=names(d)[d >= n])
}

mutate_df_field <- function(d, field, f) {
	d[[field]] <- f(d[[field]]);
	d
}

capitalize <- function(x) {
	paste0(toupper(substr(x, 1, 1)), tolower(substring(x, 2)))
}

normalize_date <- function(x) {
	x <- as.character(x) %>%
		# strip anything in parentheses
		gsub("\\([^)]+\\)", "", .) %>%
		# strip non-legal characters (allow some characters for delimited values)
		gsub("[^0-9 ,/-]", "", .) %>%
		# strip leading and trailing whitespaces
		trimws;

	patterns <- c(
		"%Y-%m-%d" = "\\d{4}-\\d{1,2}-\\d{1,2}",
		"%m/%d/%Y" = "\\d{1,2}/\\d{1,2}/\\d{4}",
		"%m/%d/%y" = "\\d{1,2}/\\d{1,2}/\\d{2}"
	);

	pattern.idx <- rep(0, length(x));
	for (i in 1:length(patterns)) {
		idx <- pattern.idx == 0;
		if (sum(idx) > 0) {
			pattern.idx[idx][ grepl(patterns[i], x[idx]) ] <- i;
		}
	}
	# default to first pattern (0 indices causes hell occurs later)
	pattern.idx[pattern.idx == 0] <- 1;

	as.Date(x, names(patterns)[pattern.idx])
}

# TODO
normalize_dates <- function(x) {
	x <- as.character(x) %>%
		# strip anything in parantheses
		gsub("\\([^)]+\\)", "", .) %>%
		# strip non-legal characters (allow some characters for delimited values)
		gsub("[^0-9 ,/-]", "", .)

	# NB this assumes that dates are separate by - and ,
	#    so it will not work for POSIX format, e.g. 2016-01-01
	xs <- strsplit(x, "-|,");

	patterns <- c(
		"%Y-%m-%d" = "\\d{4}-\\d{1,2}-\\d{1,2}",
		"%m/%d/%Y" = "\\d{1,2}/\\d{1,2}/\\d{4}",
		"%m/%d/%y" = "\\d{1,2}/\\d{1,2}/\\d{2}"
	);

	# "surgery: 12/30/10, RT: 4/4/11-5/17/11"
	# "RT: 12/2010-1/21/11"                  
	# "RT 4/4/05-5/23/05"                    
	# "RT: 3/29/10-5/4/10"    
}

