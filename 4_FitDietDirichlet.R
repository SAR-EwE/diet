#Fit SAR MICE diet compositions from the SAR diet database: the WFS-FEM
#4_FitDietDirichlet2_WFS.R method on SAR_diet_db/sar_predprey.csv.
#
#For each MICE predator group with more than one diet entry: diet proportions
#by prey group per entry (predpk), bootstrap weighted draws of entries, fit a
#Dirichlet to the bootstrap means (compositions::fitDirichlet), and take the
#marginal beta MLE, variance and 95% interval of each prey group.
#
#Differences from the WFS script:
#  - input is sar_predprey.csv; groups come from sar_mice_groups.csv
#  - each SAR entry is a published/agency diet summary (not one stomach), so
#    nstomachs is the study sample size
#  - location weights use predsource = SAR region (wloc below), diet-type
#    weights add 'est pct' and 'present' (wtype below)
#  - writes with openxlsx (no Java), to SAR_diet_db/
#UI prey groups (91-95) are kept, to be redistributed afterwards as in WFS
#5_AssignUIprey.R. 'not prey' (98) and XX sheets (remove.flag) are dropped.
#
#Run from the repo root (diet) with R 4.4.3 (compositions, reshape2, openxlsx).
#NBOOT=200 Rscript ... for a quick test.

library('compositions')
library('reshape2')
library('openxlsx')

source('paths.R')

#settings ----------------------------------------------------------------------
nbootstraps     <- as.numeric(Sys.getenv('NBOOT', 10000))
nfishavg        <- as.numeric(Sys.getenv('NFISHAVG', 1))  #fraction of a group's entries per draw (WFS: 0.3 of stomachs; SAR has few entries per group)
boot.weighted   <- FALSE   #weighted mean within a draw
sample.weighted <- TRUE    #draw entries with probability ~ w
wtype <- c(`mass pct` = 1, `vol pct` = 1, `num pct` = 2/3, `freq pct` = 1/3, `est pct` = 1/3, present = 1/6)
wloc  <- c(SAR = 1, `SAR+GOM` = 1, GOM = 2/3, `NW Atlantic` = 2/3, Caribbean = 1/3,
           `S Atlantic` = 1/3, other = 1/3, unknown = 1/3)
set.seed(1)

#data --------------------------------------------------------------------------
mod <- read.csv(file.path(dir.db, 'sar_mice_groups.csv'), stringsAsFactors = FALSE)
mod <- mod[, c('modnumber', 'modname')]
dat <- read.csv(file.path(dir.db, 'sar_predprey.csv'), stringsAsFactors = FALSE)
table(dat$py.modname, useNA = 'ifany')
table(dat$diettype, useNA = 'ifany')

dat$nstomachs[is.na(dat$nstomachs)] <- 1
dat2 <- subset(dat, !py.modname %in% 'not prey' & !is.na(py.modname) & !is.na(dietvalue) & remove.flag == 0)
cat(length(unique(dat2$predpk)), 'predator entries,', nrow(dat2), 'records\n')

##percent diet per entry ----
pd.sum <- aggregate(dietvalue ~ predpk + predsciname + pd.modnumber + pd.modname + diettype + predsource + nstomachs, data = dat2, sum)
names(pd.sum)[ncol(pd.sum)] <- 'dietsum'
dat3 <- merge(dat2, pd.sum)
dat3$dietprop <- dat3$dietvalue / dat3$dietsum
dat4 <- aggregate(dietprop ~ predpk + predsciname + pd.modnumber + pd.modname + diettype + predsource + nstomachs + py.modnumber + py.modname, data = dat3, sum)

##weights ----
dat4$wtype     <- unname(wtype[dat4$diettype]);   dat4$wtype[is.na(dat4$wtype)] <- 1/3
dat4$wlocation <- unname(wloc[dat4$predsource]);  dat4$wlocation[is.na(dat4$wlocation)] <- 1/3
dat4$w <- dat4$nstomachs * dat4$wtype * dat4$wlocation

##Dirichlet dataset ----
dat5 <- dat4[, c('pd.modnumber', 'pd.modname', 'predpk', 'predsciname', 'diettype', 'predsource',
                 'nstomachs', 'w', 'py.modnumber', 'py.modname', 'dietprop')]
dat5 <- dat5[order(dat5$pd.modnumber, dat5$predsciname, dat5$predpk), ]
dat5$py.name <- paste(sprintf('%03d', dat5$py.modnumber), dat5$py.modname, sep = '_')
write.csv(dat5, file.path(dir.db, paste0('SAR Dirichlet dataset ', Sys.Date(), '.csv')), row.names = FALSE)
dat5.pred <- unique(dat5[, 1:8])

#fit Dirichlet -----------------------------------------------------------------
predgrps <- as.data.frame(table(dat5.pred$pd.modnumber), stringsAsFactors = FALSE)
names(predgrps) <- c('pd.modnumber', 'freq'); predgrps$pd.modnumber <- as.numeric(predgrps$pd.modnumber)
predgrps$pd.modname <- paste(sprintf('%03d', predgrps$pd.modnumber), mod$modname[match(predgrps$pd.modnumber, mod$modnumber)], sep = '_')
single <- subset(predgrps, freq <= 1)
predgrps <- subset(predgrps, freq > 1)
predgrps <- predgrps[order(predgrps$pd.modnumber), ]; rownames(predgrps) <- NULL
npreds <- nrow(predgrps)
if (nrow(single)) cat('one entry only, not fitted:', paste(single$pd.modname, collapse = ', '), '\n')

pd.name <- paste(sprintf('%03d', mod$modnumber), mod$modname, sep = '_')
py.name <- sort(unique(c(pd.name, dat5$py.name)))
mat_names <- list(py.name, pd.name)
means <- means.wt <- means.boot <- beta_a <- beta_b <- mle <- var <- lower95 <- upper95 <-
  matrix(0, nrow = length(py.name), ncol = length(pd.name), dimnames = mat_names)
nentries <- setNames(rep(0, length(pd.name)), pd.name)

for (i in seq_len(npreds)) {
  cat('starting', i, 'of', npreds, '-->', predgrps$pd.modname[i], '\n')
  dati <- dat5[dat5$pd.modnumber == predgrps$pd.modnumber[i] & dat5$dietprop > 0, ]
  dati <- dcast(dati, predpk + pd.modnumber + pd.modname + nstomachs + w ~ py.name, value.var = 'dietprop', fun.aggregate = sum)
  dati[is.na(dati)] <- 0
  npreyi <- ncol(dati) - 5
  nst <- nrow(dati)
  pcols <- 6:ncol(dati)

  ##basic averages ----
  cmeans <- colMeans(dati[, pcols, drop = FALSE])
  wmeans <- apply(dati[, pcols, drop = FALSE], 2, weighted.mean, w = dati$w)
  prey.idx <- match(names(cmeans), rownames(means))
  pred.idx <- match(predgrps$pd.modname[i], colnames(means))
  means[prey.idx, pred.idx] <- cmeans
  means.wt[prey.idx, pred.idx] <- wmeans
  nentries[pred.idx] <- nst

  ##bootstrap ----
  boots <- matrix(nrow = nbootstraps, ncol = npreyi, dimnames = list(NULL, names(cmeans)))
  if (npreyi == 1) boots[, ] <- 1 else {
    sw <- dati$w / sum(dati$w)
    for (j in 1:nbootstraps) {
      ii <- sample(1:nst, ceiling(nfishavg * nst), replace = TRUE, prob = if (sample.weighted) sw else NULL)
      draw <- dati[ii, pcols, drop = FALSE]
      boots[j, ] <- if (boot.weighted) apply(draw, 2, weighted.mean, w = dati$w[ii]) else colMeans(draw)
    }
  }
  boots <- prop.table(boots, 1)
  means.boot[prey.idx, pred.idx] <- colMeans(boots)

  ##Dirichlet and marginal betas ----
  boots[boots == 0] <- 1e-6
  boots[boots == 1] <- 1 - 1e-6
  if (npreyi == 1) {
    mle[prey.idx, pred.idx] <- 1; lower95[prey.idx, pred.idx] <- 1; upper95[prey.idx, pred.idx] <- 1
    next
  }
  k <- fitDirichlet(acomp(boots))$alpha
  pa <- cbind(a = k, b = sum(k) - k)
  prop <- seq(0.0001, 1, 0.0001)
  mle.i <- prop[apply(sapply(1:npreyi, function(m) dbeta(prop, pa[m, 1], pa[m, 2])), 2, which.max)]
  mle.i <- mle.i / sum(mle.i)
  beta_a[prey.idx, pred.idx] <- pa[, 1]
  beta_b[prey.idx, pred.idx] <- pa[, 2]
  mle[prey.idx, pred.idx] <- mle.i
  var[prey.idx, pred.idx] <- pa[, 1] * pa[, 2] / ((pa[, 1] + pa[, 2])^2 * (pa[, 1] + pa[, 2] + 1))
  lower95[prey.idx, pred.idx] <- qbeta(.025, pa[, 1], pa[, 2])
  upper95[prey.idx, pred.idx] <- qbeta(.975, pa[, 1], pa[, 2])
  print(round(cbind(cmeans, wmeans, mle = mle.i, pa), 4))
}

#groups with one entry: no distribution to fit, so copy that diet into
#Avg/WtAvg/MLE (Var, L95, U95 stay 0); flagged in the n_entries sheet
for (i in seq_len(nrow(single))) {
  d1 <- dat5[dat5$pd.modnumber == single$pd.modnumber[i] & dat5$dietprop > 0, ]
  p1 <- tapply(d1$dietprop, d1$py.name, sum); p1 <- p1 / sum(p1)
  pred.idx <- match(single$pd.modname[i], colnames(means))
  means[names(p1), pred.idx] <- means.wt[names(p1), pred.idx] <- mle[names(p1), pred.idx] <- p1
  nentries[pred.idx] <- 1
}

#plots -------------------------------------------------------------------------
pdf(file.path(dir.db, paste0('SAR MLE diet plots ', Sys.Date(), '.pdf')), onefile = TRUE)
for (i in seq_len(npreds)) {
  ii <- which(colnames(means) == predgrps$pd.modname[i])
  st <- data.frame(a = beta_a[, ii], b = beta_b[, ii], mle = mle[, ii])
  st <- st[st$mle >= 0.001 & st$a > 0, ]
  if (!nrow(st)) next
  st <- st[order(st$mle), ]
  x <- seq(0, 1, 0.001)
  y <- sapply(seq_len(nrow(st)), function(j) dbeta(x, st$a[j], st$b[j]))
  cols <- rainbow(nrow(st))
  matplot(x, y, type = 'l', lwd = 2, col = cols, lty = 1, main = paste0(predgrps$pd.modname[i], ' (n=', nentries[ii], ')'),
          xlab = 'Diet Proportion', ylab = 'Beta Probability')
  legend('topright', legend = rev(paste(rownames(st), round(st$mle, 2))), col = rev(cols), lty = 1, lwd = 2, cex = 0.7)
}
dev.off()

#output ------------------------------------------------------------------------
wb <- createWorkbook()
for (s in c('Avg', 'WtAvg', 'MLE', 'Var', 'L95', 'U95')) {
  addWorksheet(wb, s)
  m <- switch(s, Avg = means, WtAvg = means.wt, MLE = mle, Var = var, L95 = lower95, U95 = upper95)
  writeData(wb, s, as.data.frame(m), rowNames = TRUE)
}
addWorksheet(wb, 'n_entries')
writeData(wb, 'n_entries', data.frame(pd.name = names(nentries), n_entries = nentries,
                                      method = ifelse(names(nentries) %in% predgrps$pd.modname, 'Dirichlet fit',
                                               ifelse(names(nentries) %in% single$pd.modname, 'single entry: diet copied', 'no data'))))
f.out <- file.path(dir.db, paste0('SAR DietMaster ', Sys.Date(), '.xlsx'))
saveWorkbook(wb, f.out, overwrite = TRUE)
cat('fitted', npreds, 'predator groups ->', f.out, '\n')
