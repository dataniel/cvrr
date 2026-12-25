# The currency a filing states its amounts in.
#
# Almost every Danish filing is in kroner, and it is tempting to assume all of
# them are. Over 4,304 filings, 4,293 are purely DKK -- and eight are not: six
# report in Canadian dollars and two in US dollars. A ninth kind, three filings
# of one company, is USD throughout with a single stray DKK fact, a nil
# long-term liability, tagged in the wrong unit.
#
# Eight filings is a fifth of a percent, and it is exactly the kind of thing
# that never shows up in a spot check and quietly puts Canadian dollars into a
# krone aggregate. So every function that hands out amounts hands out the
# currency beside them.
#
# All currencies present are returned, joined, rather than a dominant one:
# `"DKK+USD"` is the truth about those three filings, and a caller filtering on
# `"DKK"` should not be given them.
#
# From the unit and the file of each fact, one answer per file, named by it.
# A corpus has a million facts and four or five units, so each unit is read
# once.
.filing_currencies <- function(unit, file) {
  files <- unique(file)
  out <- stats::setNames(rep(NA_character_, length(files)), files)
  if (is.null(unit)) return(out)
  u <- unique(unit)
  cur <- ifelse(!is.na(u) & grepl("iso4217", u, ignore.case = TRUE),
                toupper(sub(".*:", "", u)), NA_character_)
  cur <- cur[match(unit, u)]
  for (k in sort(unique(cur[!is.na(cur)]))) {
    f <- unique(file[cur %in% k])
    out[f] <- ifelse(is.na(out[f]), k, paste(out[f], k, sep = "+"))
  }
  out
}
