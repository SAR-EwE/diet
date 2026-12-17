#SAR diet database: predator, prey and predator-prey tables from the flattened
#SAR Ecopath diet workbook, in the format of the WFS-FEM diet workflow
#(WFS-FEM repo, diet folder), so the result can go straight into
#4_FitDietDirichlet2 (see 4_FitDietDirichlet.R).
#
#Run order:
#  1. 1_FlattenWorkbook.R workbook -> SAR_diet_flat.csv
#  2. 2_BuildTables.R     this script (works offline)
#  3. 3_PreyTaxonomy.R    optional: taxize the prey items with no taxonomy yet
#                          (online, cached); then re-run this script
#  4. 4_FitDietDirichlet.R
#
#Tables written to <diet folder>/SAR_diet_db/ (keys in [ ]):
#  sar_mice_groups.csv   [modnumber]  SAR MICE 2.02 groups, plus import (51),
#                                     UI prey groups (91-95), not prey (98)
#                                     and not included (99), as in WFS
#  sar_full_groups.csv   [fullnum]    full SAR model groups (Full to Mice.xlsx)
#                                     -> modnumber
#  sar_predator.csv      [predpk]     one row per predator diet entry
#                                     (sheet x predator x study)
#                                     -> pd.fullnum, pd.modnumber
#  sar_prey.csv          [preyid]     one row per unique prey item (preyitem
#                                     is also unique) with taxonomy and its
#                                     usual group -> py.fullnum, py.modnumber
#  sar_predprey.csv      [dietid]     one row per diet record -> predpk, preyid;
#                                     columns of WFS 'FishDietDataset_with
#                                     groups' plus the group numbers and keys
#  sar_data_dictionary.csv            column descriptions
#
#Group assignment
#  predators: scientific name from data/sar_predator_overrides.csv, else
#    the SEAMAP cover page, else the common name matched to Gentry's
#    'Alphabetical common name' or the MICE species list. Full group from
#    the override or Gentry membership; MICE group from the MICE species list
#    by scientific name (stanza by size-range midpoint vs stanza.size, else
#    by 'juvenile'/'adult'/'age 0' in the sheet name, else the oldest stanza),
#    else from the full group; groups outside MICE -> 99 'not included'.
#  prey: MICE species list by prey scientific name (stanza species -> youngest
#    stanza), else FWRI's 'New Functional Group Decision' (cleaned with
#    data/sar_prey_group_fixes.csv) -> full group -> MICE group.
#    Unidentified prey -> UI groups, for 5_AssignUIprey-style redistribution.
#
#Run from the repo root (diet) with R >= 4.4 and readxl.

library('readxl')

source('paths.R')

flat <- read.csv(file.path(dir.diet, 'SAR_diet_flat.csv'), stringsAsFactors = FALSE, na.strings = '')
key  <- function(x) gsub('[^a-z]', '', tolower(x))           #loose name key
nz   <- function(x) !is.na(x) & x != ''
first.num <- function(x) suppressWarnings(as.numeric(sub('^\\D*?(\\d+(\\.\\d+)?).*$', '\\1', x)))
mode1 <- function(x) { x <- x[nz(x)]; if (!length(x)) NA else names(sort(table(x), decreasing = TRUE))[1] }

#==== 1. MICE groups =========================================================
sl <- read.csv(file.path(dir.spp, 'SAR MICE species list.csv'), stringsAsFactors = FALSE)
sl$sciename <- trimws(sl$sciename)
mice <- sl[!duplicated(sl$num), c('num', 'name')]
names(mice) <- c('modnumber', 'modname')
mice$mice_species <- sub(' (Age )?[0-9]+(\\+|-[0-9]+)?$', '', mice$modname)
mice$n_stanzas    <- ave(mice$modnumber, mice$mice_species, FUN = length)
mice$stanza_index <- ave(mice$modnumber, mice$mice_species, FUN = seq_along)
mice$stanza_min_mm <- sapply(mice$modnumber, function(n) suppressWarnings(as.numeric(sl$stanza.size[sl$num == n][1])))
mice$stanza_min_mm[mice$n_stanzas == 1] <- NA
mice$group_type <- ifelse(mice$n_stanzas > 1, 'stanza', 'model group')
extra <- data.frame(modnumber = c(51, 91:95, 98, 99),
                    modname = c('import', 'UI fish', 'UI crustaceans', 'UI cephalopods',
                                'UI molluscs', 'UI invertebrates', 'not prey', 'not included'),
                    group_type = c('import', rep('unidentified prey', 5), 'not prey', 'not included'))
extra$mice_species <- NA; extra$n_stanzas <- 1; extra$stanza_index <- 1; extra$stanza_min_mm <- NA
mice <- rbind(mice, extra[, names(mice)])

#pick a MICE group for a species: stanza by size, hint, or default
fn.stanza <- function(sp, len = NA, hint = NA, default = 'oldest') {
  g <- mice[mice$mice_species %in% sp, ]
  if (nrow(g) <= 1) return(list(num = g$modnumber[1], how = 'single group'))
  if (!is.na(len) && all(!is.na(g$stanza_min_mm)))
    return(list(num = g$modnumber[max(which(g$stanza_min_mm <= len))], how = 'size-range midpoint vs stanza.size'))
  if (!is.na(hint)) return(list(num = g$modnumber[if (hint == 'young') 1 else nrow(g)], how = paste('sheet name says', hint)))
  list(num = g$modnumber[if (default == 'oldest') nrow(g) else 1], how = paste('default', default, 'stanza'))
}

#==== 2. full model groups ====================================================
fb <- as.data.frame(suppressMessages(read_excel(file.path(dir.spp, 'Full to Mice.xlsx'), 'basic input',
                                                col_names = FALSE, col_types = 'text')))[-(1:3), 1:3]
names(fb) <- c('mice_xwalk', 'fullnum', 'fullname')
fb <- fb[nz(fb$fullnum), ]; fb$fullnum <- as.integer(fb$fullnum)
fb <- fb[order(fb$fullnum), c('fullnum', 'fullname', 'mice_xwalk')]
#crosswalk names -> MICE group (species-level names resolve to a stanza)
xw <- c(sharks = 1, `pelagic piscivores` = 2, `gray triggerfish` = 37, `other grouper` = 38,
        `other snapper` = 39, grunts = 40, `other demersal fish` = 41, `forage fish` = 42,
        cephalopods = 43, shrimp = 46, `benthic invertebrates` = 47, zooplankton = 48,
        phytoplankton = 49, detritus = 50, import = 51)
xw.sp <- c(`greater amberjack` = 'Greater Amberjack', gag = 'Gag', `red grouper` = 'Red Grouper',
           `snowy grouper` = 'Snowy Grouper', `black sea bass` = 'Black Seabass',
           `golden tilefish` = 'Golden Tilefish', `red snapper` = 'Red Snapper',
           `vermilion snapper` = 'Vermilion Snapper', `red porgy` = 'Red Porgy')
#the crosswalk predates MICE 2.02 for these groups
full.ovr <- c(`Adult king mackerel` = 4, `Juvenile king mackerel` = 3, `Spanish mackerel` = 6,
              `Juv spanish mackerel` = 5, `Mutton snapper` = 31, `Red snapper age 0` = 25,
              `Red snapper age 1-3` = 26, `Red snapper age 4+` = 27)
fb$modnumber <- unname(xw[fb$mice_xwalk])
j <- fb$mice_xwalk %in% names(xw.sp)
fb$modnumber[j] <- sapply(xw.sp[fb$mice_xwalk[j]], function(s) fn.stanza(s, default = 'youngest')$num)
j <- fb$fullname %in% names(full.ovr); fb$modnumber[j] <- full.ovr[fb$fullname[j]]
fb$mice_note <- ifelse(j, 'MICE 2.02 has its own group/stanza', ifelse(fb$mice_xwalk %in% names(xw.sp), 'stanza species: youngest stanza as default', NA))
fb$modname <- mice$modname[match(fb$modnumber, mice$modnumber)]
full.num <- function(name) fb$fullnum[match(key(name), key(fb$fullname))]

#==== 3. predators =============================================================
gn <- as.data.frame(suppressMessages(read_excel(file.path(dir.spp, 'Gentry_New SAR model membership refinement June 2019.xlsm'),
                                                'Alphabetical common name', col_types = 'text')))[, 1:3]
names(gn) <- c('group', 'sci', 'common'); gn <- gn[nz(gn$sci), ]
gn$sci <- trimws(gn$sci)
#Gentry names that differ from the Full to Mice names
gn.fix <- c(`Gag` = 'Gag grouper', `Birds -- oceanic piscivores` = 'Birds oceanic piscivores')
gn$group <- ifelse(gn$group %in% names(gn.fix), gn.fix[gn$group], gn$group)
ovr <- read.csv(file.path(dir.lu, 'sar_predator_overrides.csv'), stringsAsFactors = FALSE, na.strings = '')

pr <- flat[!duplicated(flat[, c('sheet', 'predator', 'source')]), ]
pr <- pr[order(pr$sheet_order), ]
pr$n_in_sheet <- ave(pr$sheet_order, pr$sheet, FUN = length)
pr$idx_in_sheet <- ave(pr$sheet_order, pr$sheet, FUN = seq_along)
pr$predpk <- paste0('SAR', sprintf('%03d', pr$sheet_order),
                    ifelse(pr$n_in_sheet > 1, letters[pr$idx_in_sheet], ''))

#common name from the sheet/predator name
cn <- sub('^XX ', '', pr$predator)
cn <- sub(' ?- ?.*$', '', cn)
cn <- trimws(gsub('\\(.*\\)|NOAA N[EW]|\\bFIM\\b|\\bGOM\\b|Yanez|\\b(19|20)[0-9]{2}\\b|\\bSC\\b|oxenford list|oil spill|Age 0|^Juvenile |\\bAdult\\b|\\bSAR\\b',
                  '', cn, ignore.case = TRUE))
lk <- rbind(data.frame(k = key(gn$common), sci = gn$sci, common = gn$common, src = 'Gentry membership'),
            data.frame(k = key(sl$common), sci = sl$sciename, common = sl$common, src = 'MICE species list'))
lk <- lk[!duplicated(lk$k), ]
m <- match(key(cn), lk$k)
m[is.na(m)] <- match(sub('s$', '', key(cn[is.na(m)])), lk$k)
m[is.na(m)] <- match(key(sub(' grouper$| snapper$', '', cn[is.na(m)], ignore.case = TRUE)), lk$k)
o <- match(paste(pr$sheet, pr$predator), paste(ovr$sheet, ovr$predator))
pr$predsciname <- ifelse(!is.na(o), ovr$predsciname[o], ifelse(nz(pr$predator_latin), pr$predator_latin, lk$sci[m]))
pr$predcommon  <- ifelse(!is.na(o) & nz(ovr$predcommon[o]), ovr$predcommon[o], ifelse(!is.na(m), lk$common[m], cn))
pr$pd.sci.source <- ifelse(!is.na(o), 'override', ifelse(nz(pr$predator_latin), 'SEAMAP cover page',
                                                          ifelse(!is.na(m), lk$src[m], NA)))
#full group
g.sci <- gn$group[match(tolower(pr$predsciname), tolower(gn$sci))]
g.com <- gn$group[match(key(pr$predcommon), key(gn$common))]
pr$pd.fullname <- ifelse(!is.na(o) & nz(ovr$pd_full_group[o]), ovr$pd_full_group[o], ifelse(!is.na(g.sci), g.sci, g.com))
pr$pd.fullnum  <- full.num(pr$pd.fullname)
pr$pd.fullname <- fb$fullname[match(pr$pd.fullnum, fb$fullnum)]
#size and stanza
rng <- strsplit(gsub('[^0-9-]', '', pr$predator_size_range), '-')
pr$predlength_min <- suppressWarnings(as.numeric(sapply(rng, `[`, 1)))
pr$predlength_max <- suppressWarnings(as.numeric(sapply(rng, `[`, 2)))
pr$predlength     <- (pr$predlength_min + pr$predlength_max) / 2
pr$predlengthtype <- ifelse(is.na(pr$predlength), NA, 'TL')
pr$predlengthunits <- 'mm'
hint <- ifelse(grepl('juv|age 0|young', pr$predator, ignore.case = TRUE), 'young',
               ifelse(grepl('adult', pr$predator, ignore.case = TRUE), 'old', NA))
#species -> MICE species group; a species listed in a lumped group and in its own
#stanza groups (e.g. king mackerel) goes to the stanza groups
fn.sp.mice <- function(sci) sapply(tolower(sci), function(s) {
  if (is.na(s) || s == '') return(NA)
  g <- mice[match(sl$name[nz(sl$sciename) & tolower(sl$sciename) == s], mice$modname), ]
  if (!nrow(g)) return(NA)
  if (any(g$n_stanzas > 1)) g <- g[g$n_stanzas > 1, ]
  g$mice_species[1] }, USE.NAMES = FALSE)
sp.mice <- fn.sp.mice(pr$predsciname)
pr$pd.modnumber <- NA; pr$pd.mice.method <- NA
for (i in seq_len(nrow(pr))) {
  if (!is.na(o[i]) && nz(ovr$pd_modnumber[o[i]])) { pr$pd.modnumber[i] <- ovr$pd_modnumber[o[i]]; pr$pd.mice.method[i] <- 'override'; next }
  if (!is.na(sp.mice[i])) {
    s <- fn.stanza(sp.mice[i], pr$predlength[i], hint[i], 'oldest')
    pr$pd.modnumber[i] <- s$num; pr$pd.mice.method[i] <- paste('MICE species list;', s$how); next
  }
  f <- fb$modnumber[match(pr$pd.fullnum[i], fb$fullnum)]
  if (!is.na(f) && f != 51) {
    sp <- mice$mice_species[mice$modnumber == f]
    if (mice$n_stanzas[mice$modnumber == f] > 1 && !pr$pd.fullname[i] %in% names(full.ovr)) {
      s <- fn.stanza(sp, pr$predlength[i], hint[i], 'oldest'); f <- s$num
      pr$pd.mice.method[i] <- paste('full group crosswalk;', s$how)
    } else pr$pd.mice.method[i] <- 'full group crosswalk'
    pr$pd.modnumber[i] <- f
  } else { pr$pd.modnumber[i] <- 99
           pr$pd.mice.method[i] <- if (is.na(f)) 'no full group' else 'full group is outside MICE (import)' }
}
pr$pd.modname <- mice$modname[match(pr$pd.modnumber, mice$modnumber)]
#full groups split by life stage follow the chosen MICE stanza
j <- pr$pd.modnumber %in% full.ovr & (is.na(pr$pd.fullnum) |
     key(mice$mice_species[match(pr$pd.modnumber, mice$modnumber)]) == key(gsub('Adult |Juvenile |Juv | age.*$', '', pr$pd.fullname)))
pr$pd.fullname[j] <- names(full.ovr)[match(pr$pd.modnumber[j], full.ovr)]
pr$pd.fullnum <- full.num(pr$pd.fullname)

#source region (for location weighting) from the free-text location
loc <- tolower(pr$location)
pr$predregion <- ifelse(is.na(loc) | loc %in% c('none', 'n/a') | grepl('journal', loc), 'unknown',
  ifelse(grepl('sar', loc) & grepl('gom|gulf', loc), 'SAR+GOM',
  ifelse(grepl('^sar|north carolina|north florida|sc&nc', loc), 'SAR',
  ifelse(grepl('gom|gulf|wfs', loc), 'GOM',
  ifelse(grepl('puerto|virgin|barbados|belize|caribbean|cuba', loc), 'Caribbean',
  ifelse(grepl('brazil', loc), 'S Atlantic',
  ifelse(grepl('north america|ne us|canada|northern us|chesepeake|nw atl', loc), 'NW Atlantic', 'other')))))))
#diet measure in WFS vocabulary; values are proportions, so '<measure> pct'
u <- tolower(paste(pr$units, pr$value_label))
ptot <- tapply(flat$proportion, paste(flat$sheet, flat$predator, flat$source), function(x) sum(!is.na(x)))
pr$diettype <- ifelse(ptot[paste(pr$sheet, pr$predator, pr$source)] == 0, 'present',
  ifelse(grepl('stomachs|frequency', u), 'freq pct',
  ifelse(grepl('number|count|abundance', u), 'num pct',
  ifelse(grepl('mm3|cubic|%v|% v|vol', u), 'vol pct',
  ifelse(grepl('w|mass|weight|biomass|%m|grams', u), 'mass pct', 'est pct')))))
pr$nstomachs_raw <- pr$sample_size
pr$nstomachs <- first.num(pr$sample_size)
pr$datsource <- 'SAR'
pr$remove.flag <- as.integer(pr$excluded_by_author)

#==== 4. prey ==================================================================
flat$preyitem <- toupper(trimws(gsub('\\s+', ' ', ifelse(nz(flat$prey_taxon), flat$prey_taxon, flat$prey_common))))
flat <- flat[nz(flat$preyitem), ]
py <- data.frame(preyitem = sort(unique(flat$preyitem)), stringsAsFactors = FALSE)
py$preyid <- paste0('PY', sprintf('%04d', seq_len(nrow(py))))
#preyitem2: same clean-up as WFS 2_UpdatePreyTaxonomy.R
p2 <- gsub('\\.', ' ', py$preyitem); p2 <- gsub('\\,.+$', '', p2); p2 <- gsub('\\(.*?\\)', '', p2)
p2 <- gsub('[[:punct:]]', '', p2); p2 <- gsub('[0-9]+', '', p2)
rmw <- c('\\bA\\b','\\bB\\b','BENTHIC','BONE','\\bC\\b','\\bCF\\b','\\bCOMPLEX\\b','\\bD\\b','EGGS',' FRAGMENTS',' GROUP',
         ' LARVA','\\bLARVAE\\b','\\bLARVAL\\b','MEGALOPA','\\bNR\\b','REMAINS','\\bSP\\b','\\bSPP\\b','\\bSPEC\\b',
         '\\bTUBES\\b','UNIDENTIFIABLE','UNIDENTIFIED','\\bUNID\\b','UNKNOWN','UNKOWN','\\bWORM\\b','ZOEA','\\bORDER\\b',
         '\\bFAMILY\\b','\\bSUBFAMILY\\b','\\bCLASS\\b','\\bPHYLUM\\b')
p2 <- trimws(gsub(' +', ' ', gsub(paste(rmw, collapse = '|'), '', p2)))
py$preyitem2 <- ifelse(p2 == '', py$preyitem, p2)
pc <- file.path(dir.wfs, 'PreyCorrections.csv')
if (file.exists(pc)) {
  pc <- read.csv(pc, stringsAsFactors = FALSE, fileEncoding = 'latin1')
  pc <- pc[nz(pc$corrected), ]
  j <- match(py$preyitem2, toupper(pc$query)); py$preyitem2[!is.na(j)] <- toupper(pc$corrected[j[!is.na(j)]])
}
#taxonomy: WFS final prey list (by preyitem, then preyitem2), then the SAR taxize cache
ranks <- c('kingdom', 'phylum', 'class', 'order', 'family', 'genus', 'species')
tx <- read.csv(file.path(dir.wfs, 'PreyList_final 2025-09-04.csv'), stringsAsFactors = FALSE, fileEncoding = 'latin1')
tx[tx == '#N/A'] <- NA
tx <- tx[!duplicated(toupper(trimws(tx$preyitem))), ]
j <- match(py$preyitem, toupper(trimws(tx$preyitem)))
j2 <- match(py$preyitem2, toupper(trimws(tx$preyitem2))); j[is.na(j)] <- j2[is.na(j)]
py[, ranks] <- tx[j, ranks]
py$tax.source <- ifelse(!is.na(j) & !is.na(py$kingdom), 'WFS prey list', NA)
f.cache <- file.path(dir.db, 'sar_prey_taxonomy_cache.csv')
if (file.exists(f.cache)) {
  cc <- read.csv(f.cache, stringsAsFactors = FALSE, na.strings = c('', 'NA'))
  j <- match(py$preyitem2, cc$preyitem2); k <- is.na(py$tax.source) & !is.na(j) & !is.na(cc$kingdom[j])
  py[k, ranks] <- cc[j[k], ranks]; py$tax.source[k] <- paste('taxize', cc$db[j[k]])
}
low <- apply(py[, rev(ranks)], 1, function(r) { r <- r[nz(r)]; if (length(r)) names(r)[1] else NA })
py$preysciname <- ifelse(is.na(low), NA, py[cbind(seq_len(nrow(py)), match(low, names(py)))])
py$preyrank <- low
py$preycommon <- sapply(split(flat$prey_common, flat$preyitem)[py$preyitem], mode1)
py$preylifestage <- ifelse(grepl('LARV', py$preyitem), 'larva', ifelse(grepl('ZOEA', py$preyitem), 'zoea',
                    ifelse(grepl('MEGALOP', py$preyitem), 'megalopa', ifelse(grepl('EGG', py$preyitem), 'egg',
                    ifelse(grepl('JUV', py$preyitem), 'juvenile', NA)))))

#prey groups per diet record: FWRI decision -> full group / UI code
fx <- read.csv(file.path(dir.lu, 'sar_prey_group_fixes.csv'), stringsAsFactors = FALSE, na.strings = '')
g <- trimws(gsub('\\$+', '', flat$prey_functional_group))
jf <- match(key(g), key(fx$raw_group))
flat$py.fullnum <- full.num(ifelse(!is.na(jf) & nz(fx$full_group[jf]), fx$full_group[jf], g))
flat$py.ui <- ifelse(!is.na(jf), fx$ui_group[jf], NA)
#records with no usable group: borrow the most common group of the same prey item
mfull <- tapply(flat$py.fullnum, flat$preyitem, function(x) as.numeric(mode1(x)))
k <- is.na(flat$py.fullnum) & is.na(flat$py.ui)
flat$py.fullnum[k] <- mfull[flat$preyitem[k]]
flat$py.group.source <- ifelse(!is.na(flat$py.ui), 'FWRI decision -> UI/import',
                        ifelse(k & !is.na(flat$py.fullnum), 'most common group of this prey item',
                        ifelse(!is.na(flat$py.fullnum), 'FWRI decision', 'unassigned')))
#still unassigned: WFS 3_AssignToModelGroups 'singular taxa' rule - if every
#assigned prey of the same genus (then family, order, class) is in one group, use it
txr <- py[match(flat$preyitem, py$preyitem), ranks]
for (r in c('genus', 'family', 'order', 'class')) {
  k <- is.na(flat$py.fullnum) & is.na(flat$py.ui) & nz(txr[[r]])
  if (!any(k)) next
  a <- unique(data.frame(t = txr[[r]], g = flat$py.fullnum)[!is.na(flat$py.fullnum) & nz(txr[[r]]), ])
  one <- names(which(table(a$t) == 1))
  j <- k & txr[[r]] %in% one
  flat$py.fullnum[j] <- a$g[match(txr[[r]][j], a$t)]
  flat$py.group.source[j] <- paste('only group of its', r)
}
#MICE: prey species in the MICE species list first, else the full group
sp.py <- fn.sp.mice(py$preysciname)[match(flat$preyitem, py$preyitem)]
flat$py.modnumber <- fb$modnumber[match(flat$py.fullnum, fb$fullnum)]
flat$py.modnumber[!is.na(flat$py.ui)] <- mice$modnumber[match(flat$py.ui[!is.na(flat$py.ui)], mice$modname)]
k <- !is.na(sp.py) & is.na(flat$py.ui)
flat$py.modnumber[k] <- sapply(sp.py[k], function(s) fn.stanza(s, default = 'youngest')$num)
flat$py.group.source[k] <- paste(flat$py.group.source[k], '; MICE group from MICE species list')
flat$py.modname <- mice$modname[match(flat$py.modnumber, mice$modnumber)]

#usual (most common) group of each prey item, for the prey table
py$py.fullnum   <- as.numeric(sapply(split(flat$py.fullnum, flat$preyitem)[py$preyitem], mode1))
py$py.fullname  <- fb$fullname[match(py$py.fullnum, fb$fullnum)]
py$py.modnumber <- as.numeric(sapply(split(flat$py.modnumber, flat$preyitem)[py$preyitem], mode1))
py$py.modname   <- mice$modname[match(py$py.modnumber, mice$modnumber)]
py$n_groups     <- sapply(split(flat$py.fullnum, flat$preyitem)[py$preyitem], function(x) length(unique(na.omit(x))))
py$n_records    <- as.integer(table(flat$preyitem)[py$preyitem])

#==== 5. predator-prey records ================================================
flat$predpk <- pr$predpk[match(paste(flat$sheet, flat$predator, flat$source), paste(pr$sheet, pr$predator, pr$source))]
flat <- flat[order(flat$sheet_order, flat$predpk), ]
flat$dietid <- paste0(flat$predpk, '_', sprintf('%03d', ave(seq_len(nrow(flat)), flat$predpk, FUN = seq_along)))
P <- pr[match(flat$predpk, pr$predpk), ]
Y <- py[match(flat$preyitem, py$preyitem), ]
dd <- data.frame(
  dietid = flat$dietid, predpk = flat$predpk, preyid = Y$preyid,
  predsciname = P$predsciname, predcommon = P$predcommon, predlength = P$predlength,
  predlengthtype = P$predlengthtype, predlengthunits = P$predlengthunits,
  pd.fullnum = P$pd.fullnum, pd.fullname = P$pd.fullname,
  pd.modnumber = P$pd.modnumber, pd.modname = P$pd.modname,
  nstomachs = P$nstomachs, diettype = P$diettype,
  preyitem = flat$preyitem, preyitem2 = Y$preyitem2, preycommon = flat$prey_common,
  py.fullnum = flat$py.fullnum, py.fullname = fb$fullname[match(flat$py.fullnum, fb$fullnum)],
  py.modnumber = flat$py.modnumber, py.modname = flat$py.modname,
  dietvalue = ifelse(P$diettype == 'present', 1, flat$proportion),
  dietvalue_raw = flat$value, dietvalue_raw_label = flat$value_label,
  dietvalue_from = ifelse(P$diettype == 'present', 'presence = 1', flat$proportion_from),
  preytax = Y$class, preygrp = flat$prey_functional_group, preylifestage = Y$preylifestage,
  Y[, ranks], py.group.source = flat$py.group.source,
  predsource = P$predregion, predlocation = P$location, datsource = 'SAR',
  remove.flag = P$remove.flag, stringsAsFactors = FALSE)
rownames(dd) <- NULL

pr$n_prey   <- as.integer(table(dd$predpk)[pr$predpk])
pr$sum_dietvalue <- round(tapply(dd$dietvalue, dd$predpk, sum, na.rm = TRUE)[pr$predpk], 4)
pred.out <- pr[, c('predpk', 'sheet', 'sheet_order', 'predator', 'predcommon', 'predsciname', 'pd.sci.source',
                   'pd.fullnum', 'pd.fullname', 'pd.modnumber', 'pd.modname', 'pd.mice.method',
                   'predlength', 'predlength_min', 'predlength_max', 'predlengthtype', 'predlengthunits',
                   'nstomachs', 'nstomachs_raw', 'diettype', 'units', 'predregion', 'location', 'year',
                   'factors', 'source', 'notes', 'toc_citation', 'toc_other_factors', 'cover_page',
                   'cover_remarks', 'excluded_by_author', 'remove.flag', 'n_prey', 'sum_dietvalue', 'datsource')]
names(pred.out)[names(pred.out) == 'location'] <- 'predlocation'
names(pred.out)[names(pred.out) == 'source'] <- 'citation'
names(pred.out)[names(pred.out) == 'units'] <- 'units_raw'
names(pred.out)[names(pred.out) == 'predator'] <- 'predator_label'
prey.out <- py[, c('preyid', 'preyitem', 'preyitem2', 'preysciname', 'preyrank', 'preycommon', 'preylifestage',
                   ranks, 'tax.source', 'py.fullnum', 'py.fullname', 'py.modnumber', 'py.modname',
                   'n_groups', 'n_records')]

#==== 6. checks and write =====================================================
stopifnot(!anyDuplicated(pred.out$predpk), !anyDuplicated(prey.out$preyid), !anyDuplicated(prey.out$preyitem),
          !anyDuplicated(dd$dietid), all(dd$predpk %in% pred.out$predpk), all(dd$preyid %in% prey.out$preyid),
          all(na.omit(c(dd$pd.modnumber, dd$py.modnumber)) %in% mice$modnumber),
          all(na.omit(c(dd$pd.fullnum, dd$py.fullnum)) %in% fb$fullnum))

dict <- read.csv(text = '
table,column,description
all,predpk,"predator diet entry id: SAR + workbook sheet order (+ letter when a sheet holds several predators or studies). PK of sar_predator"
all,preyid,"prey item id (PY + number, alphabetical by preyitem). PK of sar_prey"
sar_predprey,dietid,"diet record id: predpk_record number. PK"
all,modnumber,"SAR MICE 2.02 group number; 51 import, 91-95 unidentified (UI) prey, 98 not prey, 99 not included. PK of sar_mice_groups"
all,fullnum,"full SAR Ecopath model group number (Full to Mice.xlsx). PK of sar_full_groups"
all,pd./py. prefix,"predator / prey group assignment"
sar_predator,pd.mice.method,"how the predator MICE group (and stanza) was chosen"
sar_predator,diettype,"WFS vocabulary: mass/vol/num/freq/est pct, or present"
sar_predator,predregion,"location grouped for weighting: SAR, SAR+GOM, GOM, Caribbean, NW Atlantic, S Atlantic, other, unknown; = predsource in sar_predprey"
sar_predator,remove.flag,"1 = sheet the author marked XX"
sar_predator,sum_dietvalue,"sum of dietvalue over the entry; ~1 for proportions"
sar_prey,preyitem,"prey name as written in the workbook (column A, or the common name when A is blank), upper case; unique"
sar_prey,preyitem2,"cleaned name used for taxonomy matching (WFS rules + WFS PreyCorrections.csv)"
sar_prey,preysciname,"lowest-rank scientific name from the taxonomy; preyrank gives its rank"
sar_prey,py.fullnum,"most common full group given to this prey item across diet records (n_groups > 1 means it varies)"
sar_predprey,dietvalue,"diet proportion of the record (sheet Proportion, or value/sum); 1 for presence-only entries"
sar_predprey,dietvalue_raw,"value as given in the source (%W, %V, mm3, counts...); dietvalue_raw_label is its column header"
sar_predprey,preygrp,"FWRI New Functional Group Decision as written"
sar_predprey,py.group.source,"how the prey groups of the record were assigned"
')
out <- list(sar_mice_groups = mice, sar_full_groups = fb, sar_predator = pred.out,
            sar_prey = prey.out, sar_predprey = dd, sar_data_dictionary = dict)
for (n in names(out)) write.csv(out[[n]], file.path(dir.db, paste0(n, '.csv')), row.names = FALSE, na = '')

cat(nrow(pred.out), 'predator entries,', nrow(prey.out), 'prey items,', nrow(dd), 'diet records ->', dir.db, '\n')
cat('prey items without taxonomy:', sum(is.na(prey.out$kingdom)), '\n')
cat('predators by MICE group:\n'); print(table(pred.out$pd.modname))
cat('diet records without a prey group:', sum(is.na(dd$py.modnumber)), '\n')
