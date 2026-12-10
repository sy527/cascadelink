#' Credential, title and suffix words
#'
#' Words that [clean_name()] drops from names. `name_credentials()` returns
#' degrees, titles and business words (MD, DO, DDS, NP, PHD, DR, LLC, ...);
#' `name_suffixes()` returns JR, SR, II, III, IV.
#'
#' Some credentials are also surnames (DO, MA, PA): pass them to `keep` in
#' [clean_name()] when you link on such names.
#'
#' @return A character vector.
#' @export
name_credentials <- function() {
  c("MD", "DO", "DDS", "DMD", "DPM", "NP", "PA", "PAC", "RPAC", "FNP", "FNPC", "FNPBC", "NPC", "APRN", "APN",
    "ARNP", "CRNP", "CNP", "PNP", "ANP", "AGNP", "ACNP", "WHNP", "DNP", "MSN", "CNM", "CRNA", "CNS", "RN",
    "PHD", "MPH", "MBA", "FACS", "FACP", "FAAP", "MBBS", "JD", "OD", "DC", "DVM", "VMD", "PHARMD", "RPH",
    "DR", "MS", "MA", "LLC", "PC", "PLLC", "INC", "NMN", "NMI", "ESQ", "MDS", "MSD", "BS", "PS")
}

#' @rdname name_credentials
#' @export
name_suffixes <- function() c("JR", "SR", "II", "III", "IV")

#' Nickname table
#'
#' Common English nicknames and spelling variants mapped to one canonical
#' first name (BILL -> WILLIAM, STEPHEN -> STEVEN). Used by [canon_first()].
#'
#' @param extra More pairs, as a named character vector
#'   (`c(PEGGY = "MARGARET")`). They override the built-in ones.
#' @return A named character vector: names are variants, values canonical names.
#' @export
nickname_table <- function(extra = NULL) {
  nick <- c(BILL = "WILLIAM", BILLY = "WILLIAM", WILL = "WILLIAM", WILLY = "WILLIAM", BOB = "ROBERT",
            BOBBY = "ROBERT", ROB = "ROBERT", ROBBIE = "ROBERT", DICK = "RICHARD", RICK = "RICHARD",
            RICH = "RICHARD", RICKY = "RICHARD", JIM = "JAMES", JIMMY = "JAMES", MIKE = "MICHAEL",
            TOM = "THOMAS", TOMMY = "THOMAS", JOE = "JOSEPH", JOEY = "JOSEPH", DAVE = "DAVID", DAN = "DANIEL",
            DANNY = "DANIEL", STEVE = "STEVEN", STEPHEN = "STEVEN", CHUCK = "CHARLES", CHAS = "CHARLES",
            JACK = "JOHN", TONY = "ANTHONY", KEN = "KENNETH", KENNY = "KENNETH", LARRY = "LAWRENCE",
            ED = "EDWARD", EDDIE = "EDWARD", GREG = "GREGORY", DOUG = "DOUGLAS", RON = "RONALD",
            DON = "DONALD", SAM = "SAMUEL", BEN = "BENJAMIN", MATT = "MATTHEW", NICK = "NICHOLAS",
            ANDY = "ANDREW", DREW = "ANDREW", PETE = "PETER", PHIL = "PHILIP", PHILLIP = "PHILIP",
            JEFF = "JEFFREY", JEFFERY = "JEFFREY", TIM = "TIMOTHY", BETH = "ELIZABETH", LIZ = "ELIZABETH",
            BETTY = "ELIZABETH", PEGGY = "MARGARET", SUE = "SUSAN", DEBBIE = "DEBORAH", DEBRA = "DEBORAH",
            DEB = "DEBORAH", CINDY = "CYNTHIA", JENNY = "JENNIFER", JEN = "JENNIFER", BECKY = "REBECCA",
            SANDY = "SANDRA", HANK = "HENRY", KATHY = "KATHERINE", CATHERINE = "KATHERINE",
            KATHRYN = "KATHERINE", JON = "JONATHAN", ALEX = "ALEXANDER", FRED = "FREDERICK", GENE = "EUGENE",
            WALT = "WALTER", RAY = "RAYMOND", RANDY = "RANDALL", TERRI = "TERESA", THERESA = "TERESA",
            VICKI = "VICTORIA", JERRY = "GERALD", GERRY = "GERALD", MANNY = "MANUEL", BERT = "ALBERT",
            AL = "ALBERT")
  if (!is.null(extra)) {
    extra <- stats::setNames(toupper(extra), toupper(names(extra)))
    nick <- c(nick[!names(nick) %in% names(extra)], extra)
  }
  nick
}

#' Canonical first name
#'
#' Replaces a nickname or spelling variant with its canonical name; other names
#' are returned unchanged (upper case, letters only).
#'
#' @param x First names.
#' @param nicknames A table from [nickname_table()].
#' @return A character vector.
#' @export
#' @examples
#' canon_first(c("Bill", "william", "Stephen", "Zoe"))
canon_first <- function(x, nicknames = nickname_table()) {
  x <- letters_only(x)
  y <- unname(nicknames[x])
  ifelse(is.na(y), x, y)
}

#' Clean a name
#'
#' Upper case, removes punctuation, and drops credential, title and suffix words.
#'
#' @param x Names.
#' @param drop Words to remove. Default: [name_credentials()] and [name_suffixes()].
#' @param keep Words of `drop` to keep (e.g. `"DO"` when DO can be a surname).
#' @return A character vector.
#' @export
#' @examples
#' clean_name(c("Smith, John A. MD", "Dr. Mary O'Neil-Jones, PA-C"))
clean_name <- function(x, drop = c(name_credentials(), name_suffixes()), keep = character()) {
  s <- toupper(as.character(x)); s[is.na(s)] <- ""
  s <- gsub("\\bR?PA-C\\b|\\bPA C\\b", " ", s)
  s <- gsub("['.`]", "", s)
  s <- gsub("[^A-Z ]", " ", s)
  drop <- setdiff(toupper(drop), toupper(keep))
  vapply(strsplit(trimws(gsub("\\s+", " ", s)), " "), function(w) paste(w[nzchar(w) & !w %in% drop], collapse = " "), "")
}

#' Split a full name into last, first and middle
#'
#' @param x Full names.
#' @param format `"last_first"` ("SMITH JOHN A" or "SMITH, JOHN A") or
#'   `"first_last"` ("JOHN A SMITH"). A comma always marks the surname: what
#'   comes before the first comma is the last name.
#' @inheritParams clean_name
#' @return A data.table with `last`, `first`, `middle` (all remaining given
#'   names) and `suffix` (JR, SR, II, ...), upper case.
#' @export
#' @examples
#' parse_name(c("Smith, John A. MD", "JONES MARY", "Robert T. Brown Jr."), format = "first_last")
parse_name <- function(x, format = c("last_first", "first_last"), keep = character()) {
  format <- match.arg(format)
  raw <- toupper(as.character(x)); raw[is.na(raw)] <- ""
  suf_re <- paste0("\\b(", paste(name_suffixes(), collapse = "|"), ")\\b")
  nodot <- gsub("[.]", "", raw); hit <- regexpr(suf_re, nodot)
  suffix <- rep("", length(raw)); suffix[hit > 0] <- regmatches(nodot, hit)
  comma <- regexpr(",", raw)
  before <- ifelse(comma > 0, substr(raw, 1, comma - 1), "")
  after  <- ifelse(comma > 0, substr(raw, comma + 1, nchar(raw)), raw)
  b <- clean_name(before, keep = keep); a <- clean_name(after, keep = keep)
  out <- lapply(seq_along(raw), function(i) {
    w <- strsplit(a[i], " ")[[1]]; w <- w[nzchar(w)]
    if (nzchar(b[i])) return(c(b[i], if (length(w)) w[1] else "", paste(w[-1], collapse = " ")))
    if (!length(w)) return(c("", "", ""))
    if (format == "last_first") c(w[1], if (length(w) > 1) w[2] else "", paste(w[-(1:2)], collapse = " "))
    else c(w[length(w)], if (length(w) > 1) w[1] else "", if (length(w) > 2) paste(w[2:(length(w) - 1)], collapse = " ") else "")
  })
  m <- do.call(rbind, out)
  data.table(last = m[, 1], first = m[, 2], middle = m[, 3], suffix = suffix)
}

#' Do two first names fit?
#'
#' `TRUE` when the names are equal, one is a prefix or initial of the other
#' (`J` / `JOHN`, `BRAD` / `BRADLEY`), they share a canonical name
#' (`BILL` / `WILLIAM`), `a` equals `b_other` (another first name on record for
#' `b`), or their Jaro-Winkler similarity reaches `jw`.
#'
#' @param a,b First names.
#' @param b_other Optional other first names for `b`.
#' @param jw Minimum Jaro-Winkler similarity. Default 0.85; `NA` to skip.
#' @param prefix_min Shortest prefix that counts (1 = an initial counts).
#' @param nicknames A table from [nickname_table()], or `NULL` to skip.
#' @param blank What to return when either name is blank. Default `FALSE`.
#' @return A logical vector.
#' @export
#' @examples
#' first_name_fits(c("J", "BILL", "JON", "MARK"), c("JOHN", "WILLIAM", "JOHN", "MARY"))
first_name_fits <- function(a, b, b_other = NULL, jw = 0.85, prefix_min = 1, nicknames = nickname_table(),
                            blank = FALSE) {
  a <- letters_only(a); b <- letters_only(b)
  short <- pmin(nchar(a), nchar(b))
  fit <- a == b | (short >= prefix_min & (startsWith(a, b) | startsWith(b, a)))
  if (!is.null(nicknames)) fit <- fit | canon_first(a, nicknames) == canon_first(b, nicknames)
  if (!is.null(b_other)) { bo <- letters_only(b_other); fit <- fit | (nzchar(bo) & a == bo) }
  if (!is.na(jw)) fit <- fit | stringdist::stringsim(a, b, method = "jw", p = 0.1) >= jw
  blank_ab <- !nzchar(a) | !nzchar(b)
  fit[blank_ab] <- blank
  fit
}

#' Do two middle initials conflict?
#'
#' `TRUE` when both middle names are present and their initials differ. If
#' `a_first` is given, it is not a conflict when `a`'s first initial equals
#' `b`'s middle initial (first and middle names swapped).
#'
#' @param a,b Middle names or initials.
#' @param a_first Optional first names of `a`.
#' @return A logical vector.
#' @export
#' @examples
#' middle_initial_conflict(c("A", "ANN", "", "B"), c("B", "A", "C", "J"),
#'                         a_first = c("", "", "", "JOHN"))
middle_initial_conflict <- function(a, b, a_first = NULL) {
  ma <- substr(letters_only(a), 1, 1); mb <- substr(letters_only(b), 1, 1)
  bad <- nzchar(ma) & nzchar(mb) & ma != mb
  if (!is.null(a_first)) bad <- bad & substr(letters_only(a_first), 1, 1) != mb
  bad
}

#' Ready-made checks for matching steps
#'
#' Each returns a function to pass to `checks` in [exact_step()] or
#' [fuzzy_step()]. Give column names as they are in `x` and `y` (without the
#' `.x` / `.y` suffix).
#'
#' * `check_first_name()`: keep pairs whose first names fit ([first_name_fits()]).
#' * `check_middle_initial()`: drop pairs whose middle initials conflict
#'   ([middle_initial_conflict()]).
#' * `check_equal()`: keep pairs where a column agrees, or either side is blank
#'   (e.g. gender, birth year). With `blank_ok = FALSE` blanks fail.
#' * `check_within()`: keep pairs whose numeric difference `y - x` lies in
#'   `range` (e.g. an id issued no more than 1 year after the last record:
#'   `check_within("last_year", "issue_year", c(-Inf, 1))`).
#'
#' To write your own, use any function of the candidate pairs `d` that returns
#' one `TRUE`/`FALSE` per row, e.g.
#' `function(d) d$state.x == d$state.y | d$.score > 0.95`.
#'
#' @param x_col,y_col Column in `x` and in `y`.
#' @param y_other Optional column in `y` with another first name.
#' @param x_first Optional first-name column of `x` (allows first/middle swaps).
#' @param ... Passed to [first_name_fits()].
#' @param blank_ok Whether a blank value passes.
#' @param range Allowed range of `y - x`.
#' @return A function for `checks`.
#' @name checks
#' @export
check_first_name <- function(x_col, y_col = x_col, y_other = NULL, ...) {
  force(x_col); force(y_col); args <- list(...)
  function(d) do.call(first_name_fits, c(list(d[[paste0(x_col, ".x")]], d[[paste0(y_col, ".y")]],
                                              b_other = if (!is.null(y_other)) d[[paste0(y_other, ".y")]]), args))
}

#' @rdname checks
#' @export
check_middle_initial <- function(x_col, y_col = x_col, x_first = NULL) {
  force(x_col); force(y_col)
  function(d) !middle_initial_conflict(d[[paste0(x_col, ".x")]], d[[paste0(y_col, ".y")]],
                                       a_first = if (!is.null(x_first)) d[[paste0(x_first, ".x")]])
}

#' @rdname checks
#' @export
check_equal <- function(x_col, y_col = x_col, blank_ok = TRUE) {
  force(x_col); force(y_col)
  function(d) {
    a <- normalize_key(d[[paste0(x_col, ".x")]]); b <- normalize_key(d[[paste0(y_col, ".y")]])
    a == b | (blank_ok & (!nzchar(a) | !nzchar(b)))
  }
}

#' @rdname checks
#' @export
check_within <- function(x_col, y_col = x_col, range = c(-Inf, Inf), blank_ok = TRUE) {
  force(x_col); force(y_col)
  function(d) {
    diff <- as.numeric(d[[paste0(y_col, ".y")]]) - as.numeric(d[[paste0(x_col, ".x")]])
    ok <- diff >= range[1] & diff <= range[2]
    ok[is.na(ok)] <- blank_ok
    ok
  }
}
