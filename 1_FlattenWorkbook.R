#Flatten the SAR Ecopath diet master workbook into one long table.
#
#Input: "Master File for South Atlantic EcoPath Diet Matrix Data 139 groups.xlsx"
#(Lauren Gentry, FWC-FWRI). One sheet per predator diet study, grouped behind
#"cover page" sheets that describe a data source (SEAMAP Offshore, NOAA NE,
#FIM-FWRI, ...). Most predator sheets look like:
#  row 1        source / citation
#  rows 2-3     Location | Sample size | Units | Factors | (Year)  + values
#  row 4        note, e.g. "Original Data from SEAMAP"
#  row 5        prey header: Latin/Groups/Common | Common | %W | Proportion
#  rows 6+      prey rows (columns A-D); columns E+ hold FWRI's regrouping
#Header labels and row positions vary, so everything is found by label.
#
#Output: one row per predator-sheet x prey item, written as
#SAR_diet_flat.csv next to the workbook, plus SAR_diet_flat_sheets.csv
#(one row per sheet, with how it was parsed) for checking.
#
#Sheets after "WORKING SHEETS -->" and the Introduction/Directions/Matrix
#sheets are not diet studies and are skipped. Sheets the author prefixed "XX"
#are kept but flagged (excluded_by_author = TRUE).

library('readxl')

source('paths.R')
f.xlsx   <- file.path(dir.diet, 'Master File for South Atlantic EcoPath Diet Matrix Data 139 groups.xlsx')
f.out    <- file.path(dir.diet, 'SAR_diet_flat.csv')
f.sheets <- file.path(dir.diet, 'SAR_diet_flat_sheets.csv')

#---- helpers ---------------------------------------------------------------
fn.read <- function(sh) {
  d <- as.matrix(read_excel(f.xlsx, sheet = sh, col_names = FALSE,
                            col_types = 'text', .name_repair = 'minimal'))
  d[] <- trimws(gsub('[\r\n]+', ' ', d))
  d[d == ''] <- NA
  if (ncol(d) < 8) d <- cbind(d, matrix(NA, nrow(d), 8 - ncol(d)))
  d
}
fn.paste <- function(x) { x <- x[!is.na(x)]; if (length(x)) paste(x, collapse = '; ') else NA }
fn.num   <- function(x) suppressWarnings(as.numeric(x))
fn.key   <- function(x) sub('s$', '', gsub('[^a-z]', '', tolower(x)))
#TOTAL, TOTALS, Grand Total, 1-TOTAL, SUM, "TOTAL without..." (not "Total Stomatopods")
is.total <- function(x) grepl('^(\\d+ ?- ?)?(grand )?totals?$|^total without|^sum$', trimws(x), ignore.case = TRUE)

#prey block -> data.frame (one predator). cols: name, common, value, prop, fg
fn.block <- function(d, rows, c.name, c.common = NA, c.value = NA, c.prop = NA, c.fg = NA) {
  g <- function(cc) if (is.na(cc)) rep(NA, length(rows)) else d[rows, cc]
  data.frame(prey_taxon = g(c.name), prey_common = g(c.common),
             value = g(c.value), proportion_sheet = fn.num(g(c.prop)),
             prey_functional_group = g(c.fg), stringsAsFactors = FALSE)
}

#rows from r0 until the first row blank across cols
fn.rows <- function(d, r0, cols) {
  if (r0 > nrow(d)) return(integer(0))
  blank <- apply(is.na(d[r0:nrow(d), cols, drop = FALSE]), 1, all)
  end <- if (any(blank)) r0 + which(blank)[1] - 2 else nrow(d)
  if (end < r0) integer(0) else r0:end
}

#---- generic predator sheet ------------------------------------------------
meta.labels <- c(location = 'location', sample_size = 'sample size',
                 units = 'units', factors = 'factors', year = 'year')
name.hdr <- '^(latin|groups?|common|species|prey|functional groups|their group|manatee diet)$'

fn.parse <- function(d, sh) {
  m <- list(source = NA, location = NA, sample_size = NA, units = NA,
            factors = NA, year = NA, notes = NA)
  #metadata label row
  lab.r <- which(apply(d[1:min(6, nrow(d)), , drop = FALSE], 1,
                       function(r) any(tolower(r) == 'location', na.rm = TRUE)))[1]
  start <- 1
  if (!is.na(lab.r)) {
    labs <- tolower(d[lab.r, ])
    for (k in names(meta.labels)) {
      cc <- which(labs == meta.labels[k])[1]
      if (!is.na(cc) && lab.r < nrow(d)) m[[k]] <- d[lab.r + 1, cc]
    }
    other <- which(!is.na(labs) & !labs %in% meta.labels)
    if (length(other)) m$notes <- fn.paste(d[lab.r, other])
    if (lab.r > 1) m$source <- fn.paste(d[1:(lab.r - 1), 1])
    start <- lab.r + 2
  }
  #prey header row
  hdr <- which(grepl(name.hdr, d[, 1], ignore.case = TRUE))
  hdr <- hdr[hdr >= start & hdr <= start + 10][1]
  if (is.na(hdr)) return(list(meta = m, diet = NULL, header = NA))
  if (hdr > start) m$notes <- fn.paste(c(m$notes, apply(d[start:(hdr - 1), 1:4, drop = FALSE], 1, fn.paste)))
  if (is.na(lab.r) && hdr > 1) m$source <- fn.paste(d[1:(hdr - 1), 1])

  h <- tolower(d[hdr, ])
  c.fg  <- which(h == 'new functional group decision')[1]
  lastc <- if (!is.na(c.fg)) min(4, c.fg - 1) else 4
  cols  <- 2:lastc
  c.common <- cols[h[cols] %in% 'common'][1]
  c.prop   <- cols[grepl('^propor', h[cols])][1]
  c.value  <- cols[!is.na(h[cols]) & !cols %in% c(c.common, c.prop)][1]
  rows <- fn.rows(d, hdr + 1, 1:lastc)
  #stop at the first TOTAL row (label may sit in col A or the Common col);
  #anything below it is footnotes
  tot <- which(is.total(d[rows, 1]) | (!is.na(c.common) & is.total(d[rows, c.common])))
  if (length(tot)) rows <- rows[seq_len(tot[1] - 1)]
  #a "Common" column that actually holds the numbers (e.g. manta/devil ray)
  if (!is.na(c.common) && length(rows) &&
      mean(!is.na(fn.num(d[rows, c.common])), na.rm = TRUE) > 0.8 &&
      (is.na(c.value) || all(is.na(d[rows, c.value])))) {
    c.value <- c.common; c.common <- NA
  }
  diet <- fn.block(d, rows, 1, c.common, c.value, c.prop, c.fg)
  diet$prey_name_type <- d[hdr, 1]
  diet$value_label    <- if (is.na(c.value)) NA else d[hdr, c.value]
  list(meta = m, diet = diet, header = paste(na.omit(d[hdr, 1:lastc]), collapse = '|'))
}

#---- special sheets ---------------------------------------------------------
#Pauly et al 1998: prey rows x predator columns (with group/sum/avg columns)
fn.pauly <- function(d, sh) {
  hdr <- which(d[, 1] == 'Prey')[1]
  rows <- fn.rows(d, hdr + 1, 1); rows <- rows[!is.total(d[rows, 1])]
  pc <- which(!is.na(d[hdr, ]))[-1]
  pc <- pc[!grepl('sum|avg|whales$|dolphins$', d[hdr, pc], ignore.case = TRUE) &
             apply(!is.na(d[rows, pc, drop = FALSE]), 2, any)]
  do.call(rbind, lapply(pc, function(cc) {
    x <- data.frame(predator = d[hdr, cc], prey_taxon = d[rows, 1], prey_common = NA,
                    value = d[rows, cc], proportion_sheet = fn.num(d[rows, cc]),
                    prey_functional_group = d[rows, 1], prey_name_type = 'Prey',
                    value_label = 'Proportion', stringsAsFactors = FALSE)
    x[!is.na(x$value), ]
  }))
}
#Temporary whales: predator rows x prey-category columns; EcoPath grouping row below
fn.tempwhale <- function(d, sh) {
  rows <- fn.rows(d, 2, 1)
  fg.r <- which(d[, 1] == 'EcoPath Grouping')[1]
  pc <- which(!is.na(d[1, ]) & !d[1, ] %in% c('Literature Source', 'Total') & seq_len(ncol(d)) > 2)
  pc <- pc[!grepl('^literature|^total', d[1, pc], ignore.case = TRUE)]
  do.call(rbind, lapply(rows, function(r) {
    x <- data.frame(predator = d[r, 1], prey_taxon = d[1, pc], prey_common = NA,
                    value = d[r, pc], proportion_sheet = fn.num(d[r, pc]),
                    prey_functional_group = d[fg.r, pc], prey_name_type = 'Prey category',
                    value_label = 'Proportion', stringsAsFactors = FALSE)
    x$notes <- paste('Ecopath group:', d[r, 2], '; literature refs:', d[r, which(d[1, ] == 'Literature Source')])
    x[!is.na(x$value), ]
  }))
}
#Planktivorous sharks: two side-by-side blocks (Their group | Our group | Proportion)
fn.plankshark <- function(d, sh) {
  out <- list()
  for (c0 in c(1, 6)) {
    hdr <- which(d[, c0] == 'Their group')[1]
    rows <- fn.rows(d, hdr + 1, c0 + 1)
    x <- fn.block(d, rows, c0, NA, c0 + 2, c0 + 2, c0 + 1)
    x$prey_taxon[is.na(x$prey_taxon)] <- x$prey_functional_group[is.na(x$prey_taxon)]
    x$predator <- d[4, c0]; x$prey_name_type <- 'Their group'; x$value_label <- 'Proportion'
    x$source <- d[1, c0]; x$location <- d[3, c0]; x$sample_size <- d[3, c0 + 1]; x$units <- d[3, c0 + 2]
    out[[length(out) + 1]] <- x
  }
  do.call(rbind, out)
}
#Common Thresher: a second study (Preti 2001) in columns D-E
fn.thresher2001 <- function(d, sh) {
  hdr <- which(d[, 1] == 'Common')[1]
  rows <- fn.rows(d, hdr + 1, 1)
  x <- fn.block(d, rows, 1, NA, 4, 5, which(d[hdr, ] == 'New Functional Group Decision')[1])
  x <- x[!is.na(x$value), ]
  x$prey_name_type <- 'Common'; x$value_label <- d[hdr, 4]
  x$source <- d[4, 1]; x
}

#---- table of contents (Introduction sheet) ---------------------------------
toc <- fn.read('Introduction')
toc.h <- which(apply(toc, 1, function(r) any(r %in% 'Citation/Data Source')))[1]
toc <- data.frame(toc_name = toc[(toc.h + 1):nrow(toc), 2],
                  toc_sample_size = toc[(toc.h + 1):nrow(toc), 3],
                  toc_location = toc[(toc.h + 1):nrow(toc), 4],
                  toc_citation = toc[(toc.h + 1):nrow(toc), 5],
                  toc_other_factors = toc[(toc.h + 1):nrow(toc), 6], stringsAsFactors = FALSE)
toc <- toc[!is.na(toc$toc_name), ]
toc$toc_other_factors[toc$toc_other_factors %in% '0'] <- NA
toc <- toc[!duplicated(tolower(toc$toc_name)), ]

#---- loop over sheets -------------------------------------------------------
sheets <- excel_sheets(f.xlsx)
sheets <- sheets[4:(which(sheets == 'WORKING SHEETS -->') - 1)]

cover <- list(name = NA, desc = NA, spp = NULL)
all <- list(); log <- list()
for (i in seq_along(sheets)) {
  sh <- sheets[i]; d <- fn.read(sh)
  if (grepl('^cover', sh, ignore.case = TRUE) || grepl('cover sheet$', sh, ignore.case = TRUE)) {
    a <- d[, 1]; stop.r <- which(a %in% c('Species Information', 'Legend'))[1]
    if (is.na(stop.r)) stop.r <- min(nrow(d), 8) + 1
    cover$name <- sh
    cover$desc <- fn.paste(apply(d[1:(stop.r - 1), 1:2, drop = FALSE], 1, function(r) fn.paste(r)))
    #SEAMAP cover pages list predator Latin names and size ranges
    pr <- which(apply(d, 1, function(r) any(r %in% 'Predator Latin')))[1]
    cover$spp <- NULL
    if (!is.na(pr)) {
      h <- d[pr, ]; rr <- (pr + 1):nrow(d)
      cover$spp <- data.frame(key = fn.key(d[rr, which(h == 'Predator Common')]),
                              predator_latin = d[rr, which(h == 'Predator Latin')],
                              predator_size_range = d[rr, grep('Size Range', h)],
                              cover_remarks = d[rr, which(h == 'Remarks')], stringsAsFactors = FALSE)
    }
    log[[sh]] <- data.frame(sheet = sh, parser = 'cover page', header = NA, n_prey = 0)
    next
  }

  base <- list(meta = list(source = NA, location = NA, sample_size = NA, units = NA,
                           factors = NA, year = NA, notes = NA))
  parser <- 'generic'
  if (sh == 'Pauly Whales and Dolphins') {
    diet <- fn.pauly(d, sh); parser <- 'matrix (prey x predator)'
    base$meta$source <- fn.paste(d[1:3, 1]); base$meta$notes <- fn.paste(d[5:7, 1])
  } else if (sh == 'Temporary Whales and Dolphins') {
    diet <- fn.tempwhale(d, sh); parser <- 'matrix (predator x prey)'
    base$meta$source <- fn.paste(d[12, 1])
  } else if (sh == 'Planktivorous sharks') {
    diet <- fn.plankshark(d, sh); parser <- 'two side-by-side blocks'
  } else {
    p <- fn.parse(d, sh); base <- p; diet <- p$diet
    if (sh == 'Common Thresher' && !is.null(diet)) {
      diet$source <- p$meta$source
      diet <- rbind(diet, fn.thresher2001(d, sh)[, names(diet)])
      parser <- 'generic + 2nd study (cols D-E)'
    }
  }
  if (is.null(diet) || !nrow(diet)) {
    log[[sh]] <- data.frame(sheet = sh, parser = 'NO PREY HEADER FOUND', header = NA, n_prey = 0)
    next
  }
  #fill sheet-level metadata where the special parser did not set it per row
  for (k in names(base$meta)) {
    if (!k %in% names(diet)) diet[[k]] <- base$meta[[k]]
    else diet[[k]][is.na(diet[[k]])] <- base$meta[[k]]
  }
  if (!'predator' %in% names(diet)) diet$predator <- sh
  diet <- diet[!is.na(diet$prey_taxon) | !is.na(diet$prey_common), ]
  diet <- diet[!is.total(diet$prey_taxon), ]

  #proportions: use the sheet's Proportion column, else value / sum(value)
  v <- fn.num(diet$value)
  diet$proportion <- diet$proportion_sheet
  diet$proportion_from <- ifelse(is.na(diet$proportion_sheet), NA, 'sheet')
  for (pr in unique(diet$predator)) {
    j <- diet$predator == pr & is.na(diet$proportion)
    if (any(j) && all(is.na(diet$proportion_sheet[diet$predator == pr])) && sum(v[diet$predator == pr], na.rm = TRUE) > 0) {
      diet$proportion[j] <- v[j] / sum(v[diet$predator == pr], na.rm = TRUE)
      diet$proportion_from[j] <- 'value / sum(value)'
    }
  }

  diet$sheet <- sh; diet$sheet_order <- i
  diet$excluded_by_author <- grepl('^XX ', sh)
  diet$cover_page <- cover$name; diet$cover_description <- cover$desc
  sp <- if (!is.null(cover$spp)) cover$spp[match(fn.key(diet$predator), cover$spp$key), ] else NULL
  diet$predator_latin       <- if (is.null(sp)) NA else sp$predator_latin
  diet$predator_size_range  <- if (is.null(sp)) NA else sp$predator_size_range
  diet$cover_remarks        <- if (is.null(sp)) NA else sp$cover_remarks
  ti <- match(tolower(sh), tolower(toc$toc_name))
  if (is.na(ti)) ti <- which(startsWith(tolower(toc$toc_name), tolower(sh)))[1]
  tm <- toc[ti, ]
  diet$toc_citation <- tm$toc_citation; diet$toc_other_factors <- tm$toc_other_factors
  diet$toc_sample_size <- tm$toc_sample_size; diet$toc_location <- tm$toc_location
  all[[sh]] <- diet
  log[[sh]] <- data.frame(sheet = sh, parser = parser,
                          header = if (!is.null(base$header)) base$header else NA, n_prey = nrow(diet))
}

out <- do.call(rbind, lapply(all, function(x) x[, c(
  'sheet_order', 'sheet', 'predator', 'predator_latin', 'predator_size_range',
  'excluded_by_author', 'prey_taxon', 'prey_common', 'prey_name_type',
  'value', 'value_label', 'units', 'proportion', 'proportion_from',
  'prey_functional_group', 'location', 'sample_size', 'year', 'factors',
  'source', 'notes', 'toc_citation', 'toc_location', 'toc_sample_size',
  'toc_other_factors', 'cover_page', 'cover_description', 'cover_remarks')]))
rownames(out) <- NULL
out$value <- ifelse(is.na(fn.num(out$value)), out$value, as.character(signif(fn.num(out$value), 6)))
out$proportion <- signif(out$proportion, 6)

write.csv(out, f.out, row.names = FALSE, na = '')
log <- do.call(rbind, log); rownames(log) <- NULL
write.csv(log, f.sheets, row.names = FALSE, na = '')
cat(nrow(out), 'prey rows from', length(unique(out$sheet)), 'sheets ->', f.out, '\n')
print(table(log$parser))
