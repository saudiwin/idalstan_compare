##########FUNCTION##########################
require(matrixStats)

format.rc.binary <- function(rc, codebook = NULL, abs.val = NA, fmt.out = c('normal', 'melt')){
  fmt.out <- match.arg(fmt.out)
  require(plyr); require(dplyr)
  if (class(rc) != 'rollcall' & is.null(codebook)){stop('Must provide codebook if not RC object.')}
  if (class(rc) == 'rollcall'){codebook <- rc$codes; rc <- rc$votes}
  if (!all(names(codebook) %in% c('yea', 'any', 'notInLegis', 'missing'))){
    rc <- adply(rc, .margin = 1, .progress = 'text', .fun=function(x){
        x <- x[-1]
        o <- rep(NA, length(x))   
        o[which(x %in% codebook$yea)] <- 1
        o[which(x %in% codebook$nay)] <- 0
        o[which(x %in% codebook$missing)] <- abs.val
        o[which(x %in% codebook$notInLegis)] <- NA
        return(o)
    })
    if (fmt.out == 'normal'){
      rc <- data.frame(rc[,-1])
    }else{
      stop('Not implemented yet.')
      rc <- melt(rc)
    }
  }
  return(rc)
}

safe.update.parameters.ord <- function(all.data, vr, prior){
  inv.prior <- base::solve(prior) ##NEW
  core.stem <- as.character(vr)[2]
  if (grepl(core.stem, pattern='^mc')){
    rel.vars <- grepl(names(all.data), pattern='^bill_d(?!0$)', perl = T)
    simult.dim <- sum(rel.vars)
    loop.indices <- 1:simult.dim
    str.stem <- 'ideal'
    other.stem <- 'bill'
    ordinal.adjust <- as.numeric(grepl(core.stem, pattern='ordinal$'))
    multinomial.adjust <- 0
    core.stem <- 'mc'
    vr <- ~ mc
  }else if (grepl(core.stem, pattern='^bill')){
    rel.vars <- grepl(names(all.data), pattern='^ideal', perl = T)
    loop.indices <- 1:sum(rel.vars)
    if (all(loop.indices == 0)){loop.indices <- 1}
    simult.dim <- sum(rel.vars)
    str.stem <- 'bill'
    other.stem <- 'ideal'
    ordinal.adjust <- as.numeric(grepl(core.stem, pattern='ordinal$'))
    multinomial.adjust <- as.numeric(grepl(core.stem, pattern='multinomial$'))
    core.stem <- 'bill'
  }else{stop('str.stem not recognised')}
  ####Update all dimensions of beta simulatenously using matrix method
  paired.var <- names(all.data)[rel.vars]
  valid.votes <- subset(all.data, !is.na(final.level))
  
  sum.terms <- data.frame(placeholder = rep(0, dim(all.data)[1]))
  for (d1 in paired.var){
    for (d2 in paired.var){
      sum.terms <-  cbind(sum.terms, valid.votes$omega.ij * valid.votes[d1] * valid.votes[d2])
    }
  }    
  names(sum.terms) <- paste('m', c('placeholder', as.vector(outer(paired.var, paired.var, FUN=function(x,y){paste(x,y, sep='@')}))), sep='_')
  sum.terms <- sum.terms[names(sum.terms) != 'm_placeholder']
  
  valid.votes <- cbind(valid.votes, sum.terms)
  valid.votes$prelim <- with(valid.votes, final.level - 1/2 - omega.ij * cutpoint)

  id.dim <- length(paired.var)

  if (multinomial.adjust == 1){
    collapse.1 <- valid.votes[c('bill', 'n.level', names(sum.terms))] %>% group_by(bill, n.level) %>% summarise_all(funs(sum(.)))
    collapse.2 <- valid.votes[c('bill', 'n.level', paired.var, 'prelim')] %>% group_by(bill, n.level) %>% summarise_all(funs(sum(. * prelim)))
    collapse.2 <- collapse.2[names(collapse.2) != 'prelim']
  }else{
    collapse.1 <- valid.votes[c(core.stem, names(sum.terms))] %>% group_by_(core.stem) %>% summarise_all(funs(sum(.)))
    collapse.2 <- valid.votes[c(core.stem, paired.var, 'prelim')] %>% group_by_(core.stem) %>% summarise_all(funs(sum(. * prelim)))
    collapse.2 <- collapse.2[names(collapse.2) != 'prelim']
    
  }
  collapse <- cbind(collapse.1, collapse.2)

  update.params <- t(apply(collapse[c(names(sum.terms), paired.var)], MARGIN  = 1, FUN=function(i){
    solve(matrix(i[1:id.dim^2], nrow = id.dim) + inv.prior) %*% i[-1:-id.dim^2]
  }))
  if (id.dim == 1){update.params <- t(update.params)}
  update.params <- data.frame(update.params)
  if (multinomial.adjust == 1){
    update.params <- cbind(data.frame('bill' = collapse.1$bill, 'n.level' = collapse.1$n.level), update.params)
    names(update.params)[-1:-2] <- paste(str.stem, 1:id.dim, sep='_d')
  }else{
    update.params <- cbind(data.frame(core.stem = collapse.1[[core.stem]]), update.params)
    names(update.params)[-1] <- paste(str.stem, 1:id.dim, sep='_d')
    names(update.params)[1] <- core.stem
    
  }
  
  if (!grepl(core.stem, pattern='whip')){
    names(update.params)[grepl(names(update.params), pattern='^X|^t.new.term')] <- paste(str.stem, '_d', loop.indices, sep='')
  }else{
    if (core.stem == 'whip.bill'){
      names(update.params) <- c('bill', 'whip')
    }else{
      names(update.params) <- c('mc', 'whip')
    }
  }
  return(update.params)
}

PG.Gibbs <- function(obj, B, S, which.save = c('bill', 'cutpoint'), range.prob = NULL, prior.ideal.var = 1, prior.bill.var = 25){
  require(BayesLogit)
  if ('prob' %in% which.save){
    store.probs <- data.frame()
    if (is.null(range.prob)){stop('Provide a range!')}
  }
  if ('bill' %in% which.save){
    store.bill <- matrix(NA, nrow = (B+S), ncol = nrow(obj$bill.matrix))
  }
  if ('cutpoint' %in% which.save){
    store.cutpoint <- matrix(NA, nrow = (B+S), ncol = nrow(obj$cutpoints))
  }
  if ('ideal' %in% which.save){
    store.ideal <- matrix(NA, nrow = (B+S), ncol = nrow(obj$ideal.points))
  }
  store.scale <- matrix(NA, nrow = (B+S), ncol=4)
  running.bill <- obj$bill.matrix$bill_d1
  running.ideal <- obj$ideal.points$ideal_d1
  running.cutpoint <- obj$cutpoints$cutpoint

  prior <- obj$prior.for.gibbs
  dta <- obj$data.for.gibbs
  
  dta[c('prior_mean', 'prior_variance')] <- prior[match(paste(dta$bill, dta$n.level, sep='@@@@'), paste(prior$bill, prior$n.level, sep='@@@@')), c('prior_mean', 'prior_variance')]
  
  
  for (it in 1:(B+S)){
    if (it %% 100 == 0){cat('.')}
    dta$omega.ij <- 0
    for (d in 1:1){
      dta['omega.ij'] <- dta$omega.ij + dta[paste('ideal_d', d, sep='')] * dta[paste('bill_d', d, sep='')]
    }
    dta$omega.ij <- dta$omega.ij + dta$cutpoint
    dta$omega.ij <- rpg(nrow(dta), 1, dta$omega.ij) 
    
    running.cutpoint <- dta %>% group_by(bill, n.level) %>% summarise(term.1 = sum((final.level - 1/2) - omega.ij * (ideal_d1 * bill_d1)), term.2 = sum(omega.ij), prior_mean = mean(prior_mean), prior_variance = mean(prior_variance))
    running.cutpoint$variance <- with(running.cutpoint, term.2 + 1/prior_variance)
    running.cutpoint$mean <- with(running.cutpoint, (term.1 + prior_mean / prior_variance)/(variance))
    running.cutpoint$cutpoint <- rnorm(nrow(running.cutpoint), mean = running.cutpoint$mean, sd=sqrt(1/running.cutpoint$variance))

    dta$cutpoint <- running.cutpoint$cutpoint[match(paste(dta$bill, dta$n.level), paste(running.cutpoint$bill, running.cutpoint$n.level))]

    running.ideal <- dta %>% group_by(mc) %>% summarise(term.1 = sum((final.level - 1/2) * bill_d1 - omega.ij * bill_d1 * (cutpoint)), term.2 = sum(omega.ij * bill_d1^2), prior_mean = 0, prior_variance = prior.ideal.var)
    running.ideal$variance <- with(running.ideal, term.2 + 1/prior_variance)
    running.ideal$mean <- with(running.ideal, (term.1 + prior_mean / prior_variance)/(variance))
    running.ideal$ideal_d1 <- rnorm(nrow(running.ideal), mean = running.ideal$mean, sd=sqrt(1/running.ideal$variance))

    dta[, grepl(names(dta), pattern='^ideal_d', perl = T)] <- running.ideal[match(dta$mc, running.ideal$mc),'ideal_d1']

    running.bill <- dta %>% group_by(bill, n.level) %>% summarise(term.1 = sum((final.level - 1/2) * ideal_d1 - omega.ij * ideal_d1 * (cutpoint)), term.2 = sum(omega.ij * ideal_d1^2), prior_mean = 0, prior_variance = prior.bill.var)
    running.bill$variance <- with(running.bill, term.2 + 1/prior_variance)
    running.bill$mean <- with(running.bill, (term.1 + prior_mean / prior_variance)/(variance))
    running.bill$bill_d1 <- rnorm(nrow(running.bill), mean = running.bill$mean, sd=sqrt(1/running.bill$variance))
    dta[, grepl(names(dta), pattern='^bill_d', perl = T)] <- running.bill[match(paste(dta$bill, dta$n.level, sep='@@@@'), paste(running.bill$bill, running.bill$n.level, sep='@@@@')),grepl(names(running.bill), pattern='^bill_')]
    
    if ('bill' %in% which.save){
      store.bill[it,] <- running.bill$bill_d1
    }
    if ('cutpoint' %in% which.save){
      store.cutpoint[it,] <- running.cutpoint$cutpoint
    }
    store.scale[it,] <- c(mean(running.ideal$ideal_d1), var(running.ideal$ideal_d1), quantile(running.ideal$ideal_d1, c(0.25, 0.75)))
    if ('ideal' %in% which.save){
      store.ideal[it,] <- running.ideal$ideal_d1
    }
    if ('prob' %in% which.save){
      core.values <- unique(dta[c('bill', 'n.level', 'bill_d1','cutpoint')])
      core.values$iteration <- it
      store.probs <- rbind(store.probs, core.values)
    }
  }
  
  MAP.scale <- var(obj$ideal.points$ideal_d1)
  MAP.location <- mean(obj$ideal.points$ideal_d1)
  
  return.output <- list()
  
  if ('bill' %in% which.save){
    store.bill <- store.bill[-1:-B,]
    original.data <- obj$bill.matrix
    return.output[['bill']] <- store.bill[, match(paste(original.data$bill, original.data$n.level, sep = '@@'), paste(running.bill$bill, running.bill$n.level, sep = '@@'))]
  }
  if ('cutpoint' %in% which.save){
    store.cutpoint <- store.cutpoint[-1:-B,]
    original.data <- obj$cutpoints
    return.output[['cutpoint']] <- store.cutpoint[, match(paste(running.cutpoint$bill, running.cutpoint$n.level, sep = '@@'), paste(original.data$bill, original.data$n.level, sep = '@@'))]  
  }
  if ('ideal' %in% which.save){
    store.ideal <- store.ideal[-1:-B,]
    return.output[['ideal']] <- store.ideal
  }
  if ('prob' %in% which.save){
    store.probs <- subset(store.probs, !(iteration %in% 1:B))
    return.output[['probs']] <- store.probs
  }
  return.output[['scale']] <- store.scale
  return(return.output)
}

multinomial.mIRT <- function(votes.only, ideal.dim, prior = NULL, fixed.points = NULL, impute = FALSE, maxit = 100, plot.progress = TRUE, plot.iterations = FALSE, fix.levels = NULL, custom.level = NULL, type.matrix = NULL,
                           person.id = 'id', rc.id = 'rcid', vote.id = 'vote', return.final.loglik = TRUE, use.mq = FALSE, mq.g = NULL, mq.time = NULL, mq.signs = NULL, print.missing.bills = TRUE,keep.for.gibbs = FALSE, DK.VALUE = 0, provide.starts = NULL,
                           plot.prog.iter = 5, plot.objs = NULL, hot.starts = FALSE, std.method = 'no.std',use.mq.reg = TRUE, thresh.complete = 1e-6){
  require(plyr); require(dplyr); require(reshape2)
  
  if (use.mq == FALSE){
    mq.g <- NULL
    mq.time <- NULL
  }
  if (class(votes.only) != 'data.frame'){
    stop()
  }else{
    unique.ids <- unique(votes.only[[person.id]])
    bill.ids <- unique(votes.only[[rc.id]])
    dim.votes <- c(length(unique.ids), length(bill.ids))
    
    votes.only$vote <- votes.only[[vote.id]]
    votes.only$mc  <- votes.only[[person.id]]
    votes.only$bill <- votes.only[[rc.id]]
    votes.only <- votes.only[c(c('mc', 'bill', 'vote'), mq.g, mq.time)]
    if (use.mq == TRUE){
      names(votes.only) <- c('mc', 'bill', 'vote', 'g.identifiers', 'session')
      names(mq.signs)[which(names(mq.signs) == mq.g)] <- 'g.identifiers'
      mq.g <- 'g.identifiers'; mq.time <- 'session'
      
    }
  }
  if (!is.null(fix.levels)){
    #Add a FAKE USER with one `vote' for each level to ensure the levels are correct:
    fake.votes <- ldply(fix.levels, .fun=function(i){data.frame(vote = i)})
    names(fake.votes) <- c('bill', 'vote')
    fake.votes$mc <- '-99'
    votes.only <- base::rbind(votes.only, fake.votes)
    
    unique.ids <- unique(votes.only$mc)
    bill.ids <- unique(votes.only$bill)
    dim.votes <- c(length(unique.ids), length(bill.ids))
    
  }
  if (ideal.dim == 'custom'){
    MD2S <- FALSE
    ideal.dim <- 2
    custom.dim <- TRUE
    if (is.null(custom.level)){stop('PROVIDE DK LEVEL')}
  }else{
    custom.dim <- FALSE
  }
  if (ideal.dim == 'MD2S'){
    MD2S <- TRUE
    ideal.dim <- 3
    custom.dim <- TRUE
    if (is.null(type.matrix)){stop('PROVIDE TYPE MATRIX')}
  }else{
    custom.dim <- FALSE
  }
  if (is.null(prior)){
    print('No priors provided. Adding N(0, 1) for ideal and N(0, 25) for bills. Empricial Freq. for Cutpoints N(mu_k,25)')
    prior <- list('ideal' = diag(1, ideal.dim), 'bill' = diag(25, ideal.dim + 1))
  }
  
  cut.prior <- votes.only %>% group_by(bill, vote) %>% summarise(value = n())
  cut.prior <- ddply(cut.prior, ~bill, .fun=function(x){
    x <- arrange(x, vote)
    x$prob <- x$value/sum(x$value)
    x$running <- cumsum(x$value)/sum(x$value)
    x$sb.prob <- x$prob / (1 - (x$running - x$prob))
    x <- x[-dim(x)[1], ]
    x$sb.value <- qlogis(x$sb.prob)
    return(x)
  })
  cut.prior <- cut.prior[c('bill', 'vote', 'sb.value')]
  names(cut.prior) <- c('bill', 'n.level', 'prior_mean')
  cut.prior$prior_variance <- 25
  print(head(arrange(cut.prior, prior_mean)))
  
  if (std.method == 'holms-kennedy'){
    basis.vectors <- diag(1, ideal.dim + 1)
    basis.vectors <- basis.vectors[,-(ideal.dim + 1)]
    #basis.vectors <- c(-1, 1)
    provide.sign <- NULL
  }else if (std.method == 'mean.zero'){
    provide.sign <- fixed.points.mc[1:ideal.dim]
    provide.bill.direction <- fixed.points.bill[1:ideal.dim] ###Ensure the selected bill's signs are stable across time.
  }
  ###Generate the starting values
  if (use.mq == TRUE){
    ideal.points <- data.frame(unique(votes.only[c(mq.g, mq.time, 'mc')]))
    ideal.points <- ddply(ideal.points, .var = as.formula(paste('~', mq.g)), .fun=function(x){
      x <- arrange(x, session)
      mq.starts <- mq.signs[match(x[1, mq.g], mq.signs[[mq.g]]),]
      x$ideal_d1 <- mq.starts$starting.sign
      #x$ideal_d1 <- rnorm(dim(x)[1], sd = sqrt(mq.starts$Delta))
      #x$ideal_d1[1] <- mq.starts$starting.sign
      #x$ideal_d1[-1] <- ifelse(sign(mq.starts$starting.sign) != 0, x$ideal_d1[1] + cumsum(abs(x$ideal_d1[-1]) * sign(mq.starts$starting.sign)), x$ideal_d1[1] +cumsum(x$ideal_d1[-1]))
      return(x)
    })
    ideal.points <- ideal.points[c('ideal_d1', 'mc')]
    ideal.points <- ideal.points[, c(ideal.dim + 1, 1:ideal.dim)]
  }else{
    if (!is.null(provide.starts)){
      ideal.points <- data.frame(mc = unique(votes.only$mc))
      ideal.points <- merge(ideal.points, provide.starts, by = 'mc', all.x = TRUE)
      missing.prior.ideal <- sum(is.na(ideal.points))
      print(paste(c(missing.prior.ideal, ' observations lacking a valid prior start. Using random for missing.'), collapse=''))
      ideal.points[is.na(ideal.points)] <- rnorm(missing.prior.ideal)
      if (ncol(ideal.points) != (ideal.dim + 1)){
        stop('DIMENSIONALITY MISSMATCH')
      }else{
        if (!all.equal(names(ideal.points), c('mc', paste('ideal_d', 1:ideal.dim, sep='')))){
          stop('NAME MISMATCH')
        }
      }
    }else{
      ideal.points <- data.frame(matrix(data = rnorm(dim.votes[1] * ideal.dim, mean = 0, sd = sqrt(0.06)), nrow = dim.votes[1], ncol = ideal.dim))
      ideal.points$mc <- unique(votes.only$mc)
      colnames(ideal.points) <- c(paste('ideal_d', 1:ideal.dim, sep=''), 'mc')
      ideal.points <- ideal.points[, c(ideal.dim + 1, 1:ideal.dim)]
    }
  }
  
  ###CutPoints###
  if (class(votes.only) == 'matrix'){
    cutpoints <- adply(votes.only, .margin = 2, .fun=function(x){
      o <- unique(x); o <- o[!is.na(o)]
      o <- sort(o)
      ###REMEMBER TO CUT OFF THE LAST LEVEL for identification
      ref.level <- o[length(o)]
      o <- o[-length(o)]
      return(data.frame(n.level = o, ref.level = ref.level))})
  }else{
    cutpoints <- ddply(votes.only, .var = ~ bill, .fun=function(x){
      o <- unique(x$vote); o <- o[!is.na(o)]
      o <- sort(o)
      ###REMEMBER TO CUT OFF THE LAST LEVEL for identification
      ref.level <- o[length(o)]
      o <- o[-length(o)]
      if (length(o) == 0){
        return(data.frame())
      }else{
        return(data.frame(n.level = o, ref.level = ref.level))
      }})
  }
  names(cutpoints) <- c('bill', 'n.level', 'ref.level')
  ref.level <- unique(cutpoints[c('bill', 'ref.level')])
  cutpoints <- cutpoints[c('bill', 'n.level')]
  cutpoints[paste('bill_d', 1:ideal.dim, sep='')] <- matrix(rnorm(dim(cutpoints)[1] * ideal.dim, sd = sqrt(prior$bill[1,1])), ncol = ideal.dim)

  ord.cp <- match(paste(cutpoints$bill, '-', cutpoints$n.level), paste(cut.prior$bill, '-', cut.prior$n.level))
  cutpoints$cutpoint <- rnorm(nrow(cutpoints), mean = cut.prior$prior_mean[ord.cp], sd = sqrt(cut.prior$prior_variance[ord.cp]))  
  
  ###Bill Matrix###
  bill.matrix <- cutpoints[names(cutpoints) != 'cutpoint']

  if (custom.dim == TRUE){
    cutpoints$bill_d2[cutpoints$n.level != custom.level] <- DK.VALUE
  }
  
  bounded.levels <- cutpoints %>% group_by(bill) %>% summarise(max.level = max(n.level), min.level = min(n.level), unique.levels = length(unique(n.level)))
  
  exclu.votes <- setdiff(bill.ids, bounded.levels$bill)
  if (length(exclu.votes) > 0){
    if (print.missing.bills){
      print("Excluding the following votes for lack of variation (all same level).")
      print(exclu.votes)
    }
    
    votes.only <- subset(votes.only, !(bill %in% exclu.votes))
    new.ids <- unique(votes.only$mc)
    exclu.ids <- setdiff(unique.ids, new.ids)
    bill.ids <- unique(votes.only$bill)
    dim.votes <- c(length(new.ids), length(bill.ids))
    print('Excluding the following people for lack of votes.')
    
    print(exclu.ids)
    print(paste('Remaining votes: ', dim.votes[2]))
    bill.matrix <- subset(bill.matrix, !(bill %in% exclu.votes))
    ideal.points <- subset(ideal.points, !(mc %in% exclu.ids))
  }
  
  ###Save the initial values
  if(!is.null(fix.levels)){
    votes.only <- subset(votes.only, mc != '-99')
    votes.only$mc <- as.character(votes.only$mc)
    unique.ids <- unique(votes.only$mc)
    bill.ids <- unique(votes.only$bill)
    dim.votes <- c(length(unique.ids), length(bill.ids))
    
    ideal.points <- subset(ideal.points, mc != '-99')
  }  
  initial.points <- ideal.points
  initial.bill <- bill.matrix
  initial.cutpoints <- cutpoints  
  
  melt.votes <- votes.only
  abs.beta.j <- 0
  
  
  ###Processing to get the E-Step Values and the Relevant Parameters
  safe.bill <- initial.bill
  
  all.data <- data.frame()

  for (ot in min(bounded.levels$min.level):max(bounded.levels$max.level)){
    #Select the bills who have the relevant level
    sub.cuts <- subset(cutpoints, n.level == ot)
    sub.bill <- subset(bill.matrix, n.level == ot)
    #Select all MPs who vote at at least this level (as this need this lower level created)
    sub.votes <- subset(melt.votes, bill %in% sub.bill$bill & vote >= ot)
    sub.votes$n.level <- ot
    sub.votes[names(ideal.points)[-1]] <- ideal.points[match(sub.votes$mc, ideal.points$mc),-1]
    if (ideal.dim > 1){
      sub.votes[, paste('bill_d', 1:ideal.dim, sep='')] <- sub.bill[match(sub.votes$bill, sub.bill$bill),paste('bill_d', 1:ideal.dim, sep='')]
    }else{
      sub.votes$bill_d1 <- sub.bill$bill_d1[match(sub.votes$bill, sub.bill$bill)]
    }
    sub.votes$cutpoint <- sub.cuts$cutpoint[match(sub.votes$bill, sub.cuts$bill)]
    sub.votes$psi.ij <- 0
    if (custom.dim){
      if (MD2S == FALSE){
        sub.votes$bill_d2[sub.votes$n.level != custom.level] <- DK.VALUE
      }else{
        sub.votes$bill_d1[grepl(sub.votes$bill, pattern='^vote_')] <- 0
        sub.votes$bill_d2[grepl(sub.votes$bill, pattern='^word_')] <- 0
      }
    }
    for (d in 1:ideal.dim){
      sub.votes['psi.ij'] <- sub.votes$psi.ij + sub.votes[paste('ideal_d', d, sep='')] * sub.votes[paste('bill_d', d, sep='')]
    }
    sub.votes['psi.ij'] <- sub.votes$psi.ij + sub.votes$cutpoint
    sub.votes$omega.ij <- 1/(2 * sub.votes$psi.ij) * tanh(sub.votes$psi.ij / 2)
    all.data <- rbind(all.data, sub.votes)
    rm(sub.votes, sub.cuts)
  }

  if (impute){###Generate Data for Missing Outcomes.
    missing.votes <- subset(melt.votes, is.na(vote))
    missing.votes <- missing.votes
    bounded.levels <- bounded.levels
    ideal.points <- ideal.points
    bill.matrix <- bill.matrix
    cutpoints <- cutpoints
    if (dim(missing.votes)[1] != 0){
      missing.votes$true.vote <- missing.votes$vote
      missing.votes$vote <- bounded.levels$max.level[match(missing.votes$bill, bounded.levels$bill)]
      build.missing <- data.frame()
      for (ot in min(bounded.levels$min.level):max(bounded.levels$max.level)){
        #Select the bills who have the relevant level
        sub.cuts <- subset(cutpoints, n.level == ot)
        sub.bill <- subset(bill.matrix, n.level == ot)
        #Select all MPs who vote at at least this level (as this need this lower level created)
        sub.votes <- subset(missing.votes, bill %in% sub.bill$bill & vote >= ot)
        if (nrow(sub.votes) == 0){
          next
        }
        sub.votes$n.level <- ot
        sub.votes[names(ideal.points)[-1]] <- ideal.points[match(sub.votes$mc, ideal.points$mc),-1]
        if (ideal.dim > 1){
          sub.votes[, paste('bill_d', 1:ideal.dim, sep='')] <- sub.bill[match(sub.votes$bill, sub.bill$bill),paste('bill_d', 1:ideal.dim, sep='')]
        }else{
          sub.votes$bill_d1 <- sub.bill$bill_d1[match(sub.votes$bill, sub.bill$bill)]
        }
        sub.votes$cutpoint <- sub.cuts$cutpoint[match(sub.votes$bill, sub.cuts$bill)]
        sub.votes$psi.ij <- 0
        for (d in 1:ideal.dim){
          sub.votes['psi.ij'] <- sub.votes$psi.ij + sub.votes[paste('ideal_d', d, sep='')] * (sub.votes[paste('bill_d', d, sep='')])
        }
        sub.votes['psi.ij'] <- sub.votes$psi.ij + sub.votes$cutpoint
        sub.votes$omega.ij <- 1/(2 * sub.votes$psi.ij) * tanh(sub.votes$psi.ij / 2)
        build.missing <- rbind(build.missing, sub.votes)
        rm(sub.votes, sub.cuts)
      }
      build.missing <- arrange(build.missing, mc, bill, n.level)
      build.missing$pr.sb <- plogis(build.missing$psi.ij)
      cast.missing <- dcast(build.missing, mc + bill ~ n.level, value.var = 'pr.sb', fill = -Inf)
      
      which.na <- which(is.infinite(as.matrix(cast.missing[,-1:-2])), arr.ind = TRUE)
      impute.probs <- as.matrix(cast.missing[,-1:-2])
      impute.probs[is.infinite(impute.probs)] <- 0
      
      pbs <- matrix(NA, dim(impute.probs)[1], dim(impute.probs)[2])
      pbs[, 1] <- impute.probs[,1]
      if (ncol(pbs) > 1){
        pbs[, 2] <- impute.probs[,2] * (1-impute.probs[,1])
        if (ncol(pbs) > 2){
          for (r in 3:ncol(impute.probs)){
            pbs[,r] <- rowProds(1-impute.probs[,1:(r-1)]) * impute.probs[,r]
          }
        }
      }
      impute.probs <- pbs
      
      #impute.probs <- rowCumprods(1-impute.probs) / (1-impute.probs) * impute.probs
      #impute.probs[which.nan] <- 1
      pr.inv.cdf <- 1-rowCumsums(impute.probs)
      
      impute.probs[which.na] <- NA
      pr.inv.cdf[which.na] <- NA
      
      term.1 <- cbind(cast.missing[,1:2], (impute.probs + pr.inv.cdf))
      term.2 <- cbind(cast.missing[,1:2], (impute.probs - pr.inv.cdf))
      
      term.1 <- melt(term.1, id.vars = c('mc', 'bill'))
      term.2 <- melt(term.2, id.vars = c('mc', 'bill'))
      names(term.1)[3] <- 'n.level'
      names(term.2)[3] <- 'n.level'
      
      term.1 <- subset(term.1, !is.na(value))
      term.2 <- subset(term.2, !is.na(value))
      term.1 <- arrange(term.1, mc, bill, n.level)
      term.2 <- arrange(term.2, mc, bill, n.level)
      
      if (nrow(build.missing) != nrow(term.1)){
        build.missing <- build.missing
        stop('IMPUTE dimENSION ERROR')
      }
      build.missing$omega.ij <- build.missing$omega.ij * term.1$value
      build.missing$vote <- term.2$value * 1/2 + 1/2    
      
      rm(term.1, term.2, cast.missing, impute.probs, pr.inv.cdf, pbs)
      #####Combine the data#####
      all.data$true.vote <- all.data$vote
      all.data <- rbind(all.data, build.missing[!(names(build.missing) %in% c('pr.inv.cdf', 'pr', 'pr.sb'))])
      rm(build.missing, missing.votes)
      #all.data$vote <- ifelse(is.na(all.data$vote), all.data$pr.yes , all.data$vote)
      all.data$final.level <- ifelse(is.na(all.data$true.vote), all.data$vote, as.numeric(all.data$vote == all.data$n.level))
    }else{
      all.data <- subset(all.data, !is.na(vote))
      all.data$final.level <- as.numeric(all.data$vote == all.data$n.level) ########I think////########
      print('No Missing Data')
      impute <- FALSE
    }
  }else{##Remove Missing Data
    all.data <- subset(all.data, !is.na(vote))
    all.data$final.level <- as.numeric(all.data$vote == all.data$n.level) ########I think////########
  }  
  
  rm(melt.votes)

  print('Beginning EM:')
  for (i in 1:maxit){
    old.ideals <- ideal.points
    old.cutpoints <- cutpoints
    #############E Step#################
    all.data$psi.ij <- 0
    for (d in 1:ideal.dim){
      all.data['psi.ij'] <- all.data$psi.ij + all.data[paste('ideal_d', d, sep='')] * all.data[paste('bill_d', d, sep='')]
    }
    all.data$psi.ij <- all.data$psi.ij + all.data$cutpoint
    all.data$omega.ij <- 1/(2 * all.data$psi.ij) * tanh(all.data$psi.ij/ 2)
    all.data$omega.ij[is.na(all.data$omega.ij)] <- 1/4
    
    if (impute){
      build.missing <- all.data[which(is.na(all.data$true.vote)),]
      if (dim(build.missing)[1] == 0){break}
      all.data <- all.data[which(!is.na(all.data$true.vote)), ]
      build.missing <- arrange(build.missing, mc, bill, n.level)
      build.missing$pr.sb <- plogis(build.missing$psi.ij)
      if (sum(is.na(build.missing$pr.sb)) > 0){
        o <- build.missing
        stop()
      }
      
      cast.missing <- data.table::dcast(build.missing, mc + bill ~ n.level, value.var = 'pr.sb', fill = -Inf)
      
      which.na <- which(is.infinite(as.matrix(cast.missing[,-1:-2])), arr.ind = TRUE)
      impute.probs <- as.matrix(cast.missing[,-1:-2])
      impute.probs[is.infinite(impute.probs)] <- 0
      pbs <- matrix(NA, dim(impute.probs)[1], dim(impute.probs)[2])
      pbs[, 1] <- impute.probs[,1]
      if (ncol(pbs) > 1){
        pbs[, 2] <- impute.probs[,2] * (1-impute.probs[,1])
        if (ncol(pbs) > 2){
          for (r in 3:ncol(impute.probs)){
            pbs[,r] <- rowProds(1-impute.probs[,1:(r-1)]) * impute.probs[,r]
          }
        }
      }
      impute.probs <- pbs
      pr.inv.cdf <- 1-rowCumsums(impute.probs)
      
      impute.probs[which.na] <- NA
      pr.inv.cdf[which.na] <- NA
      
      term.1 <- cbind(cast.missing[,1:2], (impute.probs + pr.inv.cdf))
      term.2 <- cbind(cast.missing[,1:2], (impute.probs - pr.inv.cdf))
      
      term.1 <- data.table::melt(term.1, id.vars = c('mc', 'bill'))
      term.2 <- data.table::melt(term.2, id.vars = c('mc', 'bill'))
      names(term.1)[3] <- 'n.level'
      names(term.2)[3] <- 'n.level'
      
      term.1 <- term.1[which(!is.na(term.1$value)),]
      term.2 <- term.2[which(!is.na(term.2$value)),]
      term.1 <- arrange(term.1, mc, bill, n.level)
      term.2 <- arrange(term.2, mc, bill, n.level)
      
      build.missing$omega.ij <- build.missing$omega.ij * term.1$value
      build.missing$vote <- term.2$value * 1/2 + 1/2    
      
      rm(term.1, term.2, cast.missing, impute.probs, pr.inv.cdf)
      #####Combine the data#####
      all.data$true.vote <- all.data$vote
      all.data <- rbind(all.data, build.missing[!(names(build.missing) %in% c('pr.inv.cdf', 'pr', 'pr.sb'))])
      rm(build.missing)
      #all.data$vote <- ifelse(is.na(all.data$vote), all.data$pr.yes , all.data$vote)
      all.data$final.level <- ifelse(is.na(all.data$true.vote), all.data$vote, as.numeric(all.data$vote == all.data$n.level))
    }
    
    ###########################M-Step###############
    ####Kappas/CutPoints####
    all.data$psi.ij <- 0
    for (d in 1:ideal.dim){
      all.data['psi.ij'] <- all.data$psi.ij + all.data[paste('ideal_d', d, sep='')] * all.data[paste('bill_d', d, sep='')]
    }
    all.data$psi.ij <- all.data$psi.ij + all.data$cutpoint
    cutpoints <- all.data %>% group_by(bill, n.level) %>% summarise(term.1 = sum((final.level - 1/2) - omega.ij * (psi.ij - cutpoint)), term.2 = sum(omega.ij))
    cutpoints <- merge(cutpoints, cut.prior, by = c('bill', 'n.level'), all.x = TRUE)
    cutpoints$cutpoint <- with(cutpoints, (term.1 + prior_mean / prior_variance)/(term.2 + 1/prior_variance))
    all.data$cutpoint <- cutpoints$cutpoint[match(paste(all.data$bill, all.data$n.level), paste(cutpoints$bill, cutpoints$n.level))]
    
    cutpoints <- cutpoints[c('bill', 'n.level', 'cutpoint')]  
    
    ##Bills##
    if (custom.dim){
      if (MD2S == FALSE){
        custom.data <- subset(all.data, n.level == custom.level)
        if (nrow(custom.data) > 0){
          bill.zeros <- safe.update.parameters.ord(all.data = custom.data , vr = ~ bill.multinomial, prior = prior$bill[2:(ideal.dim + 1), 2:(ideal.dim + 1)])
        }else{bill.zeros <- data.frame()}
        bill.nonzero <- safe.update.parameters.ord(all.data = subset(all.data, n.level != custom.level)[!(names(all.data) %in% c('ideal_d2', 'bill_d2'))], vr = ~ bill.multinomial, prior = prior$bill[2:(ideal.dim), 2:(ideal.dim )])
        bill.nonzero$bill_d2 <- DK.VALUE
        bill.matrix <- rbind.fill(bill.zeros, bill.nonzero)
      }else{
        stop('NOT IMPLEMENTED YET')
        bill.vote <- safe.update.parameters.ord(all.data = subset(all.data, grepl(bill, pattern='^vote_'))[!(names(all.data) %in% c('ideal_d2', 'bill_d2'))], vr = ~ bill.multinomial, prior = prior$bill[2:(ideal.dim), 2:(ideal.dim )])
        all.data[, grepl(names(all.data), pattern='^bill_d1', perl = T)] <- bill.vote[match(paste(all.data$bill, all.data$n.level, sep='@@@@'), paste(bill.vote$bill, bill.vote$n.level, sep='@@@@')),grepl(names(bill.vote), pattern='^bill_')]
        
        bill.matrix <- rbind.fill(bill.zeros, bill.nonzero)
      }
    }else{
      #print(prior$bill[2:(ideal.dim + 1), 2:(ideal.dim + 1)])
      #if (idela.dim == 1){
      #  running.bill <- all.data %>% group_by(bill, n.level) %>% summarise(term.1 = sum((final.level - 1/2) * ideal_d1 - omega.ij * ideal_d1 * (cutpoint)), term.2 = sum(omega.ij * ideal_d1^2), prior_mean = 0, prior_variance = 25)
      #  running.bill$variance <- with(running.bill, term.2 + 1/prior_variance)
      #  running.bill$mean <- with(running.bill, (term.1 + prior_mean / prior_variance)/(variance))
      #  bill.matrix <- running.bill
      #  bill.matrix$bill_d1 <- bill.matrix$mean
      #}else{
        bill.matrix <- safe.update.parameters.ord(all.data = all.data, vr = ~ bill.multinomial, prior = prior$bill[2:(ideal.dim + 1), 2:(ideal.dim + 1)])
      #}
    }
    #print(head(bill.matrix))
    if (ideal.dim > 1){
      all.data[, grepl(names(all.data), pattern='^bill_d', perl = T)] <- bill.matrix[match(paste(all.data$bill, all.data$n.level, sep='@@@@'), paste(bill.matrix$bill, bill.matrix$n.level, sep='@@@@')),grepl(names(bill.matrix), pattern='^bill_')]
    }else{
      all.data$bill_d1 <- bill.matrix$bill_d1[match(paste(all.data$bill, all.data$n.level, sep='@@@@'), paste(bill.matrix$bill, bill.matrix$n.level, sep='@@@@'))]
    }
    ###Ideal Points
    if (use.mq == FALSE | ideal.dim > 1){
      ideal.points <- safe.update.parameters.ord(all.data, vr = ~ mc.ordinal, prior = prior$ideal)
      #print(c(mean(ideal.points$ideal_d1), var(ideal.points$ideal_d1)))
    }else{
      all.data$g.identifiers <- as.character(all.data[[mq.g]])
      all.data$session <- as.numeric(all.data[[mq.time]])
      unique.mcs <- unique(all.data[c('g.identifiers', 'session', 'mc')])
      
      test <- ddply(all.data, ~ g.identifiers, .fun=function(x){
        x.identifiers <- mq.signs[match(x$g.identifiers[1], mq.signs[[mq.g]]),]
        raw.i.in.g <- sort(unique(x$session))
        N.i <- length(raw.i.in.g)
        i.in.g <- seq(1, length(raw.i.in.g))
        col.x <- x %>% group_by(session) %>% summarise(idl = mean(ideal_d1), B = sum(bill_d1 * (final.level - 1/2 - omega.ij * cutpoint)), O = sum(bill_d1^2 * omega.ij))
        if (use.mq.reg == TRUE){
          reg <- as.numeric(1/prior$ideal)
          col.x$O[-1] <- col.x$O[-1] + reg
        }
        if (dim(col.x)[1] > 1){
          x.B <- col.x$B
          x.B[1] <- x.B[1] + 1/x.identifiers$starting.variance * x.identifiers$starting.sign
          x.A <- array(0, dim = rep(N.i, 2))
          x.O <- col.x$O + 1/x.identifiers$Delta
          x.O[1] <- x.O[1] + 1/x.identifiers$starting.variance
          x.O[2:(length(raw.i.in.g) -1)] <- x.O[2:(length(raw.i.in.g) -1)] + 1/x.identifiers$Delta
          diag(x.A) <- x.O
          x.A[cbind(1:(N.i-1), 2:N.i)] <- -1/x.identifiers$Delta
          x.A[cbind(2:N.i, 1:(N.i-1))] <- -1/x.identifiers$Delta
          M.step <- solve(a = x.A, b = x.B)
          out <- data.frame(session = col.x$session, ideal.points = M.step)
        }else{
          out <- data.frame(session = col.x$session, ideal.points = col.x$B/(col.x$O + 1/x.identifiers$starting.variance))
        }
        return(out)
      })
      #test <- ddply(all.data, ~ g.identifiers, .fun=function(x){
      #  x.identifiers <- mq.signs[match(x$g.identifiers[1], mq.signs[[mq.g]]),]
      #  raw.i.in.g <- sort(unique(x$session))
      #  i.in.g <- seq(1, length(raw.i.in.g))
      #  
      #  col.x <- x %>% group_by(session) %>% summarise(idl = unique(ideal_d1), B = sum(bill_d1 * (final.level - 1/2 - omega.ij * cutpoint)), O = sum(bill_d1^2 * omega.ij))
      #  if (dim(col.x)[1] == 1){
      #    out <- data.frame(session = col.x$session, ideal.points = col.x$B/(col.x$O + 1/x.identifiers$starting.variance))
      #  }else{
      #    col.x <- col.x[match(col.x$session, raw.i.in.g),]  
      #    out <- data.frame(session = col.x$session, ideal.points = build.recursion(B = col.x$B, O = col.x$O, Delta = x.identifiers$Delta, sigma.f = x.identifiers$starting.variance, mu.f = x.identifiers$starting.sign, regularise = prior$ideal)$x)
      #  }
      #  return(out)
      #})
      test$mc <- unique.mcs$mc[match(paste(test$g.identifiers, test$session, sep='~@~'), paste(unique.mcs$g.identifiers, unique.mcs$session, sep = '~@~'))]
      test$ideal_d1 <- test$ideal.points
      ideal.points <- test[c('mc', 'ideal_d1')]
    }
    ideal.points <- ideal.points[match(old.ideals$mc, ideal.points$mc),]
    #print(head(ideal.points))
    if (ideal.dim > 1){
      all.data[, grepl(names(all.data), pattern='^ideal_d', perl = T)] <- ideal.points[match(all.data$mc, ideal.points$mc),-1]
    }else{
      all.data$ideal_d1 <- ideal.points$ideal_d1[match(all.data$mc, ideal.points$mc)]
      
    }

    cutpoints[paste('bill_d', 1:ideal.dim, sep='')] <- bill.matrix[match(paste(cutpoints$bill, cutpoints$n.level, sep='@@@@'), paste(bill.matrix$bill, bill.matrix$n.level, sep='@@@@')), grepl(names(bill.matrix), pattern='^bill_')]

    #message('Parameter Stability')
    ideal.cors <- sapply(2:(ideal.dim+1), FUN=function(x){cor(ideal.points[,x], old.ideals[,x])})
    bill.cors <- sapply(3:(ideal.dim+3), FUN=function(x){cor(cutpoints[,x], old.cutpoints[,x])})
    all.cors <- c(ideal.cors, bill.cors)
    names(all.cors) <- c(names(ideal.points)[-1], names(cutpoints)[-1:-2])
    if (any(is.na(all.cors))){
      print('Emergency Stop as NA is found in variables; return output as is.')
      return(list('ideal.points' = ideal.points, 'bill.matrix' = bill.matrix))
    }
    abs.beta.j <- min(abs(bill.cors))
    #if (abs.beta.j > -1){safe.bill <- bill.matrix}
    if (any(bill.cors < -(1-1e-3)) & min(abs(bill.cors)) > 1-1e-3){stop('Unexpected Sign Flipping: Can you lower the dimensionality?')}
    if (plot.progress){
      if (i == 1 | i %% plot.prog.iter == 0){
        print(all.cors)
        if (plot.iterations){
          mlt.new <- rbind.fill(melt(ideal.points, id.vars = 'mc'), melt(bill.matrix, id.vars = 'bill'))
          names(mlt.new) <- paste('new_', names(mlt.new), sep='')
          mlt.old <- rbind.fill(melt(old.ideals, id.vars = 'mc'), melt(old.bill, id.vars = 'bill'))
          names(mlt.old) <- paste('old_', names(mlt.old), sep='')
          print(ggplot(cbind(mlt.old, mlt.new)) + geom_point(aes(x=old_value, y=new_value)) + facet_wrap(~new_variable, scales = 'free'))
        }else{
          if (is.null(plot.objs)){
            plot(data.frame(ideal.points[,-1]))
          }else{
            plot(data.frame(ideal.points[,-1], plot.objs))
          }
        }
      }
    }
    if ((1-min(all.cors)) < thresh.complete){
      print(paste('Completed at', i))
      break
    }
  }
  if (i == maxit){
    print('Did not reach tolerance in the maxiterations')
    print(paste('Minimum correlation was ', min(all.cors), sep=''))
  }
  if (return.final.loglik == TRUE){
    all.data$psi.ij <- 0
    for (d in 1:ideal.dim){
      all.data['psi.ij'] <- all.data$psi.ij + all.data[paste('ideal_d', d, sep='')] * all.data[paste('bill_d', d, sep='')]
    }
    all.data$psi.ij <- all.data$psi.ij + all.data$cutpoint
    llik <- transmute(all.data, pb = exp(psi.ij), pb = pb/(1+pb), ll.term = final.level * pb + (1-final.level) * (1-pb))
    llik <- sum(log(llik$ll.term))
  }else{llik <- NULL}
  if (keep.for.gibbs == TRUE){
    return(list('ref.level' = ref.level, 'data.for.gibbs' = all.data, log.lik = llik, 'prior.for.gibbs' = cut.prior, 'ideal.points' = ideal.points, 'bill.matrix' = cutpoints[names(cutpoints) != 'cutpoint'], 'cutpoints' = cutpoints[!grepl(names(cutpoints), pattern='^bill_')]))
  }else{
    return(list('ref.level' = ref.level, 'ideal.points' = ideal.points, 'bill.matrix' = cutpoints[names(cutpoints) != 'cutpoint'], 'cutpoints' = cutpoints[!grepl(names(cutpoints), pattern='^bill_')], log.lik = llik))
  }
}

pred.multinom.probs <- function(obj, x.levels = NULL){
  if (is.null(x.levels)){
    #x.levels <- as.numeric(quantile(obj$ideal.points$ideal_d1, seq(0,1,by=0.1)))
    x.levels <- seq(-3, 3, by=0.25)
  } 
  x.levels <- matrix(x.levels, ncol=1)
  xb <- data.frame('bill' = obj$bill.matrix$bill, 'n.level' = obj$bill.matrix$n.level, 'xb' = as.matrix(obj$bill.matrix[,-1:-2]) %*% t(x.levels))
  pred <- data.frame(xb, 'cutpoint' = obj$cutpoints$cutpoint)
  pred[grepl(names(pred), pattern='^xb')] <- sapply(1:sum(grepl(names(pred), pattern='^xb')), FUN=function(p){
    pred[paste('xb', p, sep='.')] + pred$cutpoint
  })
  pred[paste('prob', 1:sum(grepl(names(pred), pattern='^xb')), sep='.')] <- sapply(pred[grepl(names(pred), pattern='^xb')], FUN=function(p){exp(p)/(1+exp(p))})
  pred <- pred[grepl(names(pred), pattern='^bill|^n.level|^prob')]
  rownames(pred) <- NULL
  pred <- melt(pred, id.vars = c('bill', 'n.level'))
  names(pred) <- c('bill', 'n.level', 'ideal.point', 'value')
  pred <- dcast(pred, bill + ideal.point ~ n.level, value.var = 'value', fill = -Inf)
  
  which.na <- which(is.infinite(as.matrix(pred[,-1:-2])), arr.ind = TRUE)
  impute.probs <- as.matrix(pred[,-1:-2])
  impute.probs[is.infinite(impute.probs)] <- 0
  pbs <- matrix(NA, dim(impute.probs)[1], dim(impute.probs)[2])
  pbs[, 1] <- impute.probs[,1]
  if (ncol(pbs) > 1){
    pbs[, 2] <- impute.probs[,2] * (1-impute.probs[,1])
    if (ncol(pbs) > 2){
      for (r in 3:ncol(impute.probs)){
        pbs[,r] <- rowProds(1-impute.probs[,1:(r-1)]) * impute.probs[,r]
      }
    }
  }
  impute.probs <- pbs
  impute.probs <- cbind(impute.probs, 1-rowSums(impute.probs))
  impute.probs[which.na] <- NA
  
  #pred <- dcast(pred, bill + ideal.point ~ n.level, value.var = 'value', fill = 0)
  #impute.probs <- as.matrix(pred[,-1:-2])
  #impute.probs <- rowCumprods(1-impute.probs, na.rm = T) / (1-impute.probs) * impute.probs
  #  impute.probs <- cbind(impute.probs, 1-rowSums(impute.probs))
  #impute.probs[impute.probs == 0] <- NA

  impute.probs <- melt(cbind(pred[,1:2], impute.probs), id.vars = c('bill', 'ideal.point'))
  impute.probs <- subset(impute.probs, !is.na(value))
  impute.probs$ideal.point <- x.levels[as.numeric(gsub(impute.probs$ideal, pattern='^prob.', replacement = ''))]
  names(impute.probs)[3] <- 'n.level'
  
  bm <- obj$bill.matrix
  bm$str.level <- paste('', bm$n.level, sep='')
  
  impute.probs$n.level <- bm$n.level[match(paste(impute.probs$bill, impute.probs$n.level, sep = ' ~@~ '), paste(bm$bill, bm$str.level, sep = ' ~@~ '))]
  match.level <- obj$ref.level$ref.level[match(impute.probs$bill, obj$ref.level$bill)]
  impute.probs$n.level <- ifelse(is.na(impute.probs$n.level), match.level, impute.probs$n.level)
  return(impute.probs)
}

q.function <- function(ad, ideal.dim, bill.matrix, ideal.points, cutpoints, prior.list, search.var = 'bill_d'){
  cdll <- cdll.function(ad, ideal.dim, search.var)
  ideal.p <- sum(ideal.points$ideal_d1^2/(2 * prior.list$x))
  bill.p <- sum(bill.matrix[paste(search.var, '1', sep='')]^2/(2 * prior.list$b))
  cut.p <- sum((cutpoints$cutpoint-cutpoints$prior.mean)^2/(2 * prior.list$k))
  return(c(cdll, cdll - ideal.p - bill.p - cut.p))
}
cdll.function <- function(ad, ideal.dim, search.var){
  ad$psi.ij <- 0
  for (d in 1:ideal.dim){
    ad['psi.ij'] <- ad$psi.ij + ad[paste('ideal_d', d, sep='')] * ad[paste(search.var, d, sep='')]
  }
  ad$psi.ij <- ad$psi.ij + ad$cutpoint
  if (search.var != 'bill_d'){
    return(sum(ad$psi.ij * (ad$s.ij) - ad$omega.ij/2 * ad$psi.ij^2))
  }else{
    return(sum(ad$psi.ij * (ad$final.level - 1/2) - ad$omega.ij/2 * ad$psi.ij^2))    
  }
}

build.recursion <- function(B, O, Delta, sigma.f, mu.f, regularise = NULL){
  if (is.null(regularise)){regularise <- 0}else{regularise <- as.numeric(regularise)}
  time.points <- length(B)
  O <- O + regularise
  if (time.points != length(O)){
    stop('B and O different lengths')
  }
  c.i <- rep(NA, time.points)
  d.i <- rep(NA, time.points)
  for (i in time.points:1){
    if (i == time.points){
      c.i[i] <- 1/(1 + Delta * O[i])
      d.i[i] <- Delta * B[i] * c.i[i]
    }else if (i == 1){
      #c.i[i] <- 1/(1 + Delta/sigma.f + Delta * B[i] - c.i[i+1])
      #c.i[!is.finite(c.i)] <- 1
      #d.i[i] <- (d.i[i+1] + mu.f + Delta * B[i]) * c.i[i]
    }else{
      c.i[i] <- 1/(2+Delta * O[i] - c.i[i+1])
      d.i[i] <- (d.i[i+1] + Delta * B[i]) * c.i[i]
    }
  }
  
  recursive.x <- rep(NA, time.points)
  for (i in c(seq(2, time.points), 1)){
    if (i == 2){
      recursive.x[2] <- (c.i[2] * (mu.f + Delta * B[1])/((1+Delta/sigma.f) * O[1]) + d.i[2])/(1-c.i[2])
    }else if (i == 1){
      recursive.x[1] <- (recursive.x[2] - d.i[2])/c.i[2]
    }else{
      recursive.x[i] <- c.i[i] * recursive.x[i-1] + d.i[i]
    }
  }
  return(list('x' = recursive.x, 'slope' = c.i, 'intercept' = d.i))
}

pred.multinom.CUSTOM <- function(obj, x.levels = NULL, crossprod = TRUE){
  if(is.null(x.levels)){
    x.levels <- expand.grid('ideal_d1' = quantile(obj$ideal.points$ideal_d1, seq(0,1,by=0.1)), 'ideal_d2' = quantile(obj$ideal.points$ideal_d2, seq(0,1,by=0.1)))
  }else{
    if (crossprod){
      x.levels <- expand.grid('ideal_d1' = x.levels$X1, 'ideal_d2' = x.levels$X2)
    }else{
      x.levels <- data.frame(do.call('cbind', x.levels)) 
    }
  }
  xb <- data.frame('bill' = obj$bill.matrix$bill, 'n.level' = obj$bill.matrix$n.level, 'xb' = as.matrix(obj$bill.matrix[,-1:-2]) %*% t(x.levels))
  pred <- data.frame(xb, 'cutpoint' = obj$cutpoints$cutpoint)
  pred[grepl(names(pred), pattern='^xb')] <- sapply(1:sum(grepl(names(pred), pattern='^xb')), FUN=function(p){
    pred[paste('xb', p, sep='.')] + pred$cutpoint
  })
  pred[paste('prob', 1:sum(grepl(names(pred), pattern='^xb')), sep='.')] <- sapply(pred[grepl(names(pred), pattern='^xb')], FUN=function(p){exp(p)/(1+exp(p))})
  pred <- pred[grepl(names(pred), pattern='^bill|^n.level|^prob')]
  rownames(pred) <- NULL
  pred <- melt(pred, id.vars = c('bill', 'n.level'))
  pred <- ddply(pred, ~ bill + variable, .fun=function(x){
    x <- arrange(x, n.level)
    sb <- x$value
    pb <- cumprod(1-sb)/(1-sb) * sb
    pb <- c(pb, 1-sum(pb))
    return(data.frame(t(pb)))
  })
  pred$variable <- as.numeric(gsub(pred$variable, pattern='^prob.', replacement = ''))
  pred[c('ideal_d1', 'ideal_d2')] <- x.levels[pred$variable,]
  pred <- pred[!(names(pred) %in% c('variable'))]
  pred <- melt(pred, id.vars = c('bill', 'ideal_d1', 'ideal_d2'))
  return(pred)
}

build.scattermatrix <- function(dta, cols, fmt_names, return = 'gg'){
  build.scatter <- data.frame()
  for (m in cols){
    for (m2 in cols){
      if (m == m2){next}
      o <- dta[c(m, m2)]
      names(o) <- c('var.1', 'var.2')
      o$facet.1 <- m
      o$facet.2 <- m2
      build.scatter <- rbind(build.scatter, o)
    }
  }
  build.scatter$facet.1 <- as.character(build.scatter$facet.1)
  build.scatter$facet.2 <- as.character(build.scatter$facet.2)
  if (!is.null(fmt_names)){
    build.scatter$facet.1 <- factor(fmt_names[match(build.scatter$facet.1, cols)], levels = fmt_names, ordered = TRUE)
    build.scatter$facet.2 <- factor(fmt_names[match(build.scatter$facet.2, cols)], levels = fmt_names, ordered = TRUE)
  }
  cor.scatter <- build.scatter %>% group_by(facet.1, facet.2) %>% summarise(cor = cor(var.1, var.2, use = 'complete'))
  
  
  max.ideal <- apply(dta[cols], MARGIN = 2, FUN=function(i){quantile(i, 0.975, na.rm=T)})
  min.ideal <- apply(dta[cols], MARGIN = 2, FUN=function(i){quantile(i, 0.025, na.rm=T)})
  
  cor.scatter$max.of.1 <- max(max.ideal)
  cor.scatter$min.of.1 <- min(min.ideal)
  cor.scatter$max.of.2 <- max(max.ideal)
  cor.scatter$min.of.2 <- min(min.ideal)
  
  gg.obj <- ggplot(build.scatter) + geom_point(aes(x=var.1,y=var.2)) + facet_grid(facet.2 ~ facet.1) + theme_bw() +
    xlab('') + ylab('') +
    geom_text(aes(x=min.of.1, y=max.of.2, label = round(cor, digits = 2)), data = cor.scatter)
  
  if (return == 'all'){
    return(list('scatter' = build.scatter, 'cor' = cor.scatter, 'gg' = gg.obj)) 
  }else{
    return(list('gg' = gg.obj))
  }
}
