# cvrr 0.2.0

## Finding and fetching

* New `find_reports()` shows what companies have published, and in which
  formats, without downloading it. The hits are kept in the folder, and
  `read_hits()` reads them again.
* `fetch_reports()` takes `type = "xbrl"`, `"pdf"`, `"xhtml"` or `"all"`, and
  `fallback = TRUE` makes the formats an order of preference. `"xml"` still works
  for `"xbrl"`. The contact address can be set once, as `CVR_CONTACT`.

## XBRL

* `read_reports()` is about six times faster on one core.
* New checks: notes against their lines, equity that moved without a reason,
  key figures, and figures that are hardly plausible.
* A cost the statement adds is an income, and is below zero in the panel. It was
  counted as a cost, so EBITDA was off by twice the amount in 78 cases of 4,304
  filings.
* Fixed asset notes: depreciation filed with a minus, and the group's notes, are
  read right. Growth is no longer worked out across a change of currency.
* `xbrl_*`, `check_*` and the ratios take what `read_reports()` returned, and an
  unknown name of a statement is an error, not an empty table.

## Printed reports

* 299 of 330 public reports are verified, 249 before. Part of it is better
  reading, and part is fairer checks.
* `pdf_extract()` has the same levels for every report, `level_1`, `level_2` and
  on, beside the printed ones, and `place` to put a name where it belongs.
* `pdf_extract()` gives `"key_figures"` and `"panel"` too, and `pdf_compare()`
  compares fixed assets.
* `accounts` has `basis`. Group and parent are told apart in the cash flow, the
  equity and the notes, and an equity statement over several years has each
  movement in its own year.
* A company name set in two lines on the front page is read whole.
* `pdf_write()` has sheets for key figures and for companies side by side.
  It needs openxlsx2 1.12.
