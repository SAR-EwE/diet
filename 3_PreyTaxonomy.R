#Taxonomy for SAR diet prey items that are not in the WFS prey list.
#
#Reads SAR_diet_db/sar_prey.csv (from 2_BuildTables.R), queries NCBI and then
#ITIS with taxize for each preyitem2 that has no taxonomy, and appends the
#results to SAR_diet_db/sar_prey_taxonomy_cache.csv. Items already in the
#cache (found or not) are skipped, so the script can be stopped and re-run.
#Re-run 2_BuildTables.R afterwards to use the cache.
#
#Online: sends prey names only. Needs R with taxize (R 4.4.3 here). An NCBI API
#key in ENTREZ_KEY speeds it up but is not required.

library('taxize')

source('paths.R')
f.prey  <- file.path(dir.db, 'sar_prey.csv')
f.cache <- file.path(dir.db, 'sar_prey_taxonomy_cache.csv')
ranks   <- c('kingdom', 'phylum', 'class', 'order', 'family', 'genus', 'species')

py <- read.csv(f.prey, stringsAsFactors = FALSE, na.strings = '')
cache <- if (file.exists(f.cache)) read.csv(f.cache, stringsAsFactors = FALSE, na.strings = c('', 'NA')) else
  data.frame(preyitem2 = character(), setNames(replicate(7, character()), ranks), db = character())
q <- sort(unique(py$preyitem2[is.na(py$kingdom)]))
q <- q[!q %in% cache$preyitem2]
#not taxa
q <- q[!grepl('TRASH|PLASTIC|SEDIMENT|SAND|ROCK|DEBRIS|HOOK|BAIT|PAPER|DETRIT|ORGANIC|UNKNOWN|MASS|DIGESTED|REMAINS|^FISH$|^MATTER', q)]
cat(length(q), 'prey names to query\n')

fn.query <- function(x, db) {
  for (k in 1:5) {
    r <- tryCatch(suppressMessages(tax_name(x, get = ranks, db = db, ask = FALSE, messages = FALSE)),
                  error = function(e) e)
    if (!inherits(r, 'error')) return(r)
    if (!grepl('rate|429|API|timeout|503|502', conditionMessage(r), ignore.case = TRUE)) return(NULL)
    Sys.sleep(3 * k)
  }
  NULL
}

new <- list()
for (i in seq_along(q)) {
  r <- fn.query(q[i], 'ncbi'); db <- 'ncbi'
  ok <- function(x) !is.null(x) && !is.null(x$kingdom) && !is.na(x$kingdom[1])
  if (!ok(r)) { r2 <- fn.query(q[i], 'itis'); if (ok(r2)) { r <- r2; db <- 'itis' } }
  row <- data.frame(preyitem2 = q[i], as.list(setNames(rep(NA_character_, 7), ranks)), db = NA_character_)
  if (!is.null(r) && !is.null(r$kingdom) && !is.na(r$kingdom[1])) {
    #a database returns only the ranks it has
    row[1, ranks] <- sapply(ranks, function(k) if (k %in% names(r)) as.character(r[[k]][1]) else NA_character_)
    row$db <- db
  }
  new[[length(new) + 1]] <- row
  if (i %% 25 == 0 || i == length(q)) {
    cache <- rbind(cache, do.call(rbind, new)); new <- list()
    write.csv(cache, f.cache, row.names = FALSE, na = '')
    cat(i, 'of', length(q), '-', sum(!is.na(cache$kingdom)), 'found so far\n')
  }
}
cat('done:', sum(!is.na(cache$kingdom)), 'of', nrow(cache), 'cached names have taxonomy\n')
