#Daily/weekly/monthly/quarterly download only (no indicators, no consolidated output)
library(quantmod)
library('zoo')
library(dplyr)
e <- globalenv()
e.prod <- 0
wd <- getwd()
#if (e.prod)wd <-"C:\\Users\\bvh89\\OneDrive\\Documents\\directory1"
myenv <- e
directory <- myenv$workDir


e$scriptDir <- paste(wd, "/", sep = "")
  source(paste(e$scriptDir,"envall.R" , sep =""), echo = FALSE)

if (!exists("foo", mode = "function")) source(paste(e$scriptDir, 'myfun-dplyr.R', sep ="") ,echo = FALSE)

# Always read/write files under ./datanoinds relative to current working directory.
outputDir <- paste(wd, "/datanoinds/", sep = "")
dir.create(outputDir, recursive = TRUE, showWarnings = FALSE)


symbolfile_candidates <- c("tickerdaily.txt", "tickerrdaily.txt", "tickersdaily.txt", "dailytickers.txt", "dsilaytickers.txt")
symbol_paths <- file.path(outputDir, symbolfile_candidates)
existing_symbol_path <- symbol_paths[file.exists(symbol_paths)]

if (length(existing_symbol_path) == 0) {
  stop(paste("No ticker file found in", outputDir, "Expected one of:", paste(symbolfile_candidates, collapse = ", ")))
}

symbol_path <- existing_symbol_path[1]
symbolfile <- basename(symbol_path)
print(symbol_path)

# Accept either a CSV with a Ticker column or a plain text file with one ticker per line.
symbols_raw <- readLines(symbol_path, warn = FALSE)
symbols_raw <- trimws(symbols_raw)
symbols_raw <- symbols_raw[symbols_raw != ""]

if (length(symbols_raw) > 0 && grepl("ticker", tolower(symbols_raw[1]))) {
  symbols_raw <- symbols_raw[-1]
}

symbolslist <- data.frame(Ticker = unique(sort(symbols_raw)), stringsAsFactors = FALSE)

mylist1 <- symbolslist$Ticker
print(rcnt <- nrow(symbolslist))
for (i in 1:rcnt) {
  tryCatch({
    element1 <- as.character(mylist1[i])
    print(paste("Processing:", element1))
    print(element1)
    if (element1 == "GSPC") getSymbols("^GSPC", src = 'yahoo', from = '2023-01-01')
    else if (element1 == "VIX") getSymbols("^VIX", src = 'yahoo', from = '2023-01-01')
    else if (element1 == "IXIC") getSymbols("^IXIC", src = 'yahoo', from = '2023-01-01')
    else getSymbols(element1,src = 'yahoo', from = '2023-01-01')
    
    
  element1_lower <- tolower(element1)          # or stringr::str_to_lower(element1)

  # use dedicated filename vars (avoid reusing element1wk/element1mnth later)
  elename <- paste0(element1_lower, ".txt")
  element1wkfnme <- paste0(element1_lower, "wk.txt")
  element1mnthfnme <- paste0(element1_lower, "mnth.txt")
  element1qrtrfnme <- paste0(element1_lower, "qrtr.txt")
    
    element1ticker <- eval(parse(text = element1))
    element1ticker <- na.locf(na.locf(element1ticker, na.rm = FALSE), fromLast = TRUE, na.rm = FALSE)
    write.zoo(element1ticker, file = paste(outputDir, elename, sep = ''))

    zobj <- element1ticker
    df1 <- as.data.frame(coredata(zobj))
    colnames(df1) <- c("Open", "High", "Low", "Close", "Volume", "Adjusted")
    
    df1 <- mutate(df1, High = round(as.numeric(High), digits = 3), Low = round(as.numeric(Low), digits = 3))
    df1 <- mutate(df1, Close = round(as.numeric(Close), digits = 3), Open = round(as.numeric(Open), digits = 3))
    
    zobjnu <- xts(order.by = index(zobj), df1)
    element1wk <- to.weekly(zobjnu)
    element1mnth <- to.monthly(zobjnu)
    element1qrtr <- to.quarterly(zobjnu)
    
    write.zoo(element1wk, file = paste(outputDir, element1wkfnme, sep = ''))
    write.zoo(element1mnth, file = paste(outputDir, element1mnthfnme, sep = ''))
    write.zoo(element1qrtr, file = paste(outputDir, element1qrtrfnme, sep = ''))

  }, error = function(e) {
    print(paste("Error processing", element1, ":", conditionMessage(e)))
    # Continue with next symbol
  })
}

