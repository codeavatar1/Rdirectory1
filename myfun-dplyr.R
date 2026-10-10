library('quantmod')
library('dplyr')

#OneDrive path 



getXTSInds <-function(lxts1)
{
  lxts <- as.xts(lxts1)
  lrows <- nrow(lxts)
  tosample <- 20
  if(lrows < tosample) tosample <- lrows

  sma20 <- EMA(Cl(lxts), n = tosample)
  stoch20 <- stoch(HLC(lxts), nFastK = tosample, nFastD = 3, nSlowD = 3)
  rsi14 <- RSI(Cl(lxts), n = 14)        # corrected parameter name
  atr <- ATR(HLC(lxts))                 # default n = 14

  pd <- tryCatch(periodicity(lxts)$scale, error = function(e) NA)
  if(!is.na(pd) && tolower(pd) == "daily"){
    adx_all <- ADX(HLC(lxts), n = 14)   # uses quantmod/TTR ADX
    # ADX column is named "ADX"
    adx14 <- adx_all[ , "ADX"]
    cci14 <- CCI(HLC(lxts), n = 14)    # uses quantmod/TTR CCI
  } else {
    adx14 <- xts(rep(NA_real_, lrows), order.by = index(lxts))
    cci14 <- xts(rep(NA_real_, lrows), order.by = index(lxts))
  }

  dfIndCols <- as.data.frame(cbind(sma20, stoch20, atr, rsi14, adx14, cci14))
  return(dfIndCols) 
  
  
}


getOHLC <- function(df) {
    # return Open/High/Low/Close as matrix using dplyr
    return(as.matrix(dplyr::select(as.data.frame(df), Open, High, Low, Close)))
}

getPivots <- function(row, y) {
    # Accepts a numeric vector (Open,High,Low,Close) or named vector/data.frame row.
    high <- if ("High" %in% names(row)) as.numeric(row[["High"]]) else as.numeric(row[2])
    low  <- if ("Low"  %in% names(row)) as.numeric(row[["Low"]])  else as.numeric(row[3])
    close<- if ("Close"%in% names(row)) as.numeric(row[["Close"]]) else as.numeric(row[4])

    P <- mean(c(high, low, close))            # pivot point = (High+Low+Close)/3
    if (y == 1) retval <- P
    if (y == 2) retval <- 2 * P - high        # support/resistance formulas
    if (y == 3) retval <- P - (high - low)
    if (y == 4) retval <- 2 * P - low
    if (y == 5) retval <- P + (high - low)

    return(signif(retval, 6))
}

getAllPivots <- function(mOHLC) {
    # mOHLC can be a matrix, data.frame or xts with columns Open,High,Low,Close (order required if unnamed)
    ds <- as.data.frame(mOHLC)
    # ensure necessary columns are present; if unnamed, assume order Open,High,Low,Close
    if (!all(c("High", "Low", "Close") %in% colnames(ds))) {
        colnames(ds)[1:4] <- c("Open", "High", "Low", "Close")
    }

    P   <- rowMeans(ds[, c("High", "Low", "Close")], na.rm = FALSE)
    pS1 <- 2 * P - ds$High
    pS2 <- P - (ds$High - ds$Low)
    pR1 <- 2 * P - ds$Low
    pR2 <- P + (ds$High - ds$Low)

    mfinal <- cbind(
        pSx = signif(P, 5),
        pS1 = signif(pS1, 5),
        pS2 = signif(pS2, 5),
        pR1 = signif(pR1, 5),
        pR2 = signif(pR2, 5)
    )
    return(as.matrix(mfinal))
}

#shift function syntax 
shift <- function(d, k) rbind(tail(d, k), head(d, - k), deparse.level = 0)
getPreviousClose <- function(mOHLC) {
    ds <- as.data.frame(mOHLC)
    ds <- dplyr::mutate(ds, PrevClose = dplyr::lag(Close, n = 1L, default = 0))
    return(as.matrix(ds[, 'PrevClose', drop = FALSE]))
}

#KeyreersalDn function
getkeyReversalDn <- function(df) {
    ds <- as.data.frame(df)
    ds <- ds %>%
        dplyr::mutate(pHigh = dplyr::lag(High),
                      pClose = dplyr::lag(Close))
    cond <- !is.na(ds$pHigh) & !is.na(ds$pClose) & (ds$High > ds$pHigh) & (ds$Close < ds$pClose)
    ds$keyHighDn <- ifelse(cond, ds$High, 0.0)
    return(as.numeric(ds$keyHighDn))
}


#keyreversalup

#KeyUp reversal function
getkeyReversalUp <- function(df) {
    ds <- as.data.frame(df)
    ds <- ds %>%
        dplyr::mutate(pLow = dplyr::lag(Low),
                      pClose = dplyr::lag(Close))
    cond <- !is.na(ds$pLow) & !is.na(ds$pClose) & (ds$Low < ds$pLow) & (ds$Close > ds$pClose)
    ds$keyLowUp <- ifelse(cond, ds$Low, 0.0)
    return(as.numeric(ds$keyLowUp))
}

#True Renge 
getTR <- function(m) {
    ds <- as.data.frame(m)
    ds <- ds %>% dplyr::mutate(prevClose = dplyr::lag(Close),
                               tr1 = High - Low,
                               tr2 = abs(High - prevClose),
                               tr3 = abs(Low  - prevClose),
                               TR = pmax(tr1, tr2, tr3, na.rm = TRUE))
    return(as.numeric(ds$TR))
}


#getVols function for SD and vols 
getVols <- function(x) {
    ds <- as.data.frame(x)
    ds <- ds %>%
        dplyr::mutate(ret = c(0, diff(log(Close))),
                      PCHG = ret * 100,
                      AvgRet = zoo::rollapply(PCHG, 20, mean, fill = NA, align = 'right'),
                      SD20   = zoo::rollapply(PCHG, 20, sd,   fill = NA, align = 'right'),
                      ProbRet = pnorm(PCHG, mean = AvgRet, sd = SD20, lower.tail = TRUE) * 100)
    mret <- ds[, c('PCHG', 'AvgRet', 'SD20', 'ProbRet')]
    return(as.matrix(signif(mret, 5)))
}

#getVols1 using dplyr package 
getVols1 <- function(x) {
    m <- as.matrix(x)

    temp <- c(0, diff(log(m[, c('Close')])))

    df <- as.data.frame(cbind(temp))
    df <- mutate(df, PCHG = temp * 100)
    
    samp30 <- dplyr::sample_n(df, 30)
    mn <- round(mean(as.numeric(samp30$PCHG)), 4)
    stdev <- round(sd(as.numeric(samp30$PCHG)), 4)
    df$AvgRet <- mn
    df$SD20 <- stdev

    print("Before TRPROb")

    df <- dplyr::mutate(df, ProbRet1 = pnorm(as.numeric(PCHG), mean = mn, sd = stdev), ProbRet = round(ProbRet1 * 100, 3))



    mret <- df[, c('PCHG', 'AvgRet', 'SD20', 'ProbRet')]
    #mret <- signif(mret, 5)
    return(as.matrix(mret))

}



#getDIS unction

getDIs <- function(x) {

    ts2 <- as.data.frame(x)
    diffs <- as.data.frame(cbind('DIp' = diff(ts2[, c('High')]), 'DIn' = diff(ts2[, c('Low')])))
    diffs <- rbind(c(0, 0), diffs)
ts2 <-cbind(ts2,diffs)
    ts2 <- mutate(ts2, DIp = ifelse(DIp > 0, DIp, 0), DIn = ifelse(DIn < 0, DIn, 0))
    ts2 <- mutate(ts2, DIp  = round(DIp, 2),DIn =round(DIn, 2) )
    return(ts2[, c('DIp', 'DIn')])
    }

#getTR1 function using dplyr
getTR1 <- function(m) {
    ds <- as.data.frame(m)
    ds <- ds %>% dplyr::mutate(LClose = dplyr::lag(Close),
                               TRHigh = ifelse(High - LClose > 0, High, LClose),
                               TRLow  = ifelse(Low  - LClose < 0, Low,  LClose),
                               NuTR = round(TRHigh - TRLow, 3))
    samp30 <- dplyr::sample_n(ds, 20)
    mn <- round(mean(as.numeric(samp30$NuTR), na.rm = TRUE), 4)
    stdev <- round(sd(as.numeric(samp30$NuTR), na.rm = TRUE), 4)
    ds <- ds %>% dplyr::mutate(TRProb1 = pnorm(as.numeric(NuTR), mean = mn, sd = stdev),
                               TRProb = round(TRProb1 * 100, 3))
    return(ds[, c('NuTR', 'TRProb')])
}
#getTRs with mean and sd 
getTRSeed <- function(m,mn, stdev) {
    ds <- as.data.frame(m)




    ds <- dplyr::mutate(ds, LClose = lag(Close, n = 1L))
    ds <- dplyr::mutate(ds, TRHigh = ifelse(High - LClose > 0, High, LClose))
    ds <- dplyr::mutate(ds, TRLow = ifelse(Low - LClose < 0, Low, LClose))
    ds <- dplyr::mutate(ds, NuTR = round(TRHigh - TRLow, 3))
    
    
    
    lmn <- mn
    
    lstdev <- stdev



    print("Before TRPROb")
    dfFilter <- dplyr::mutate(ds, TRProb1 = pnorm(as.numeric(NuTR), mean = lmn, sd = lstdev), TRProb = round(TRProb1 * 100, 3))
    dfFilter <- dplyr::mutate(dfFilter, TRMean = lmn, TRSD = lstdev)
    ds1 <- dfFilter
    return(ds1[, c('NuTR', 'TRProb')])

}

#getVolswith sseed values for madn and sdhjyu
#getVols function for SD and vols 
getVolsSeed <- function(x) {
    m <- as.matrix(x)

    temp <- c(0, diff(log(m[, c('Close')])))

    df <- as.data.frame(cbind(temp))
    df <- mutate(df, PCHG = temp * 100)
    df$AvgRet <- rollapply(df$PCHG, 20, mean, fill = NA, align = 'right', na.rm = TRUE)

    df$SD20 <- runSD(n = 20, df$PCHG)
    samp30 <- dplyr::sample_n(df, 20)
    mn <- mean(as.numeric(samp30$PCHG), na.rm = TRUE)
    stdev <- sd(as.numeric(samp30$PCHG), na.rm = TRUE)
    df$AvgRet <- mn

    df$SD20 <- stdev

    #df <- mutate(df, ProbRet = pnorm(PCHG, mean = AvgRet, sd = SD20, lower.tail = TRUE) * 100)
    df <- mutate(df, ProbRet = pnorm(PCHG, mean = mn, sd = stdev, lower.tail = TRUE) * 100)

    mret <- df[, c('PCHG', 'AvgRet', 'SD20', 'ProbRet')]
    mret <- signif(mret, 5)
    return(as.matrix(mret))

}



#getVols with maen and sd values in inuts. 
#getVols function for SD and vols 
getVolSeed <- function(x,mn, stdev) {
    m <- as.matrix(x)

    temp <- c(0, diff(log(m[, c('Close')])))

    df <- as.data.frame(cbind(temp))
    
    df <- mutate(df, PCHG = temp * 100)
    df$AvgRet <- as.numeric(mn)

    df$SD20 <- as.numeric(stdev)

    df <- mutate(df, ProbRet1 = pnorm(PCHG, mean =AvgRet , sd = SD20), ProbRet = round(ProbRet1, 4) * 100)


    mret <- df[, c('PCHG','AvgRet','SD20', 'ProbRet')]
    
    return(as.matrix(mret))
}
getkeyReversalDnAndUp <- function(ldf) {
    ds <- as.data.frame(ldf)
    ds <- dplyr::mutate(ds,
        pHigh  = dplyr::lag(High),
        pLow   = dplyr::lag(Low),
        pClose = dplyr::lag(Close)
    )
    condHigh <- !is.na(ds$pHigh) & !is.na(ds$pClose) & (ds$High > ds$pHigh) & (ds$Close < ds$pClose)
    condLow  <- !is.na(ds$pLow)  & !is.na(ds$pClose) & (ds$Low  < ds$pLow)  & (ds$Close > ds$pClose)
    ds$keyHighDn <- ifelse(condHigh, ds$High, 0.0)
    ds$keyLowUp  <- ifelse(condLow,  ds$Low,  0.0)
    ds <- dplyr::select(ds, -pHigh, -pLow, -pClose)
    if (inherits(ldf, "xts")) {
        idx <- zoo::index(ldf)
        extra_xts <- xts::xts(ds[, c("keyHighDn", "keyLowUp")], order.by = idx)
        return(cbind(ldf, extra_xts))
    }
    return(ds)
}
