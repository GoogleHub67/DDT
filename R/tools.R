library(changepoint)
library(portfolio)

# Normalize a vector to have unit length 1
normalize.vector <- function(x) {
  n <- norm(as.matrix(x), 'F')
  if (n == 0) return(x)
  x / n
}

# Get log returns of a time series
getLogReturns <- function(x) {
  x <- as.matrix(x)
  n <- nrow(x)
  if (n < 2) stop("Time series must have at least 2 rows.")
  log(x[2:n, , drop = FALSE] / x[1:(n - 1), , drop = FALSE])
}

# Use package changepoint to get change points of a multivariate time series
getcpt <- function(mts) {
  mts <- as.matrix(mts)
  cpt <- apply(mts, 2, function(j) {
    # Remove NAs to prevent smooth.spline from crashing
    valid_idx <- which(!is.na(j))
    j_clean <- j[valid_idx]
    
    price.smooth.ts <- smooth.spline(x = valid_idx, y = j_clean)
    price.ts.spline <- splinefun(x = valid_idx, y = j_clean)
    
    # class = FALSE returns a vector of change point indices directly
    price.cpt <- cpt.mean(price.smooth.ts$y, method = "PELT", class = FALSE)
    
    # Map indices back to the original time scale
    price.cpt.x <- valid_idx[price.cpt]
    price.cpt.y <- price.ts.spline(price.cpt.x)
    
    return(list(
      spline.smooth = price.smooth.ts,
      spline.fun = price.ts.spline,
      cpt.x = price.cpt.x,
      cpt.y = price.cpt.y
    ))
  })
  return(cpt)
}

plot.mts <- function(x, cpt, ylab = "Value", filename, plot.all.cpt = FALSE) {
  x <- as.matrix(x)
  
  # Only call dev.off() if a PNG file device was actually opened
  if (!missing(filename)) {
    png(paste0(filename, "_%03d.png"), width = 11, height = 8.5, units = "in", res = 96)
    on.exit(dev.off())
  }
  
  p <- ncol(x)
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par), add = TRUE)
  
  for (page in 1:ceiling(p / 4)) {
    par(mfrow = c(2, 2))
    startIndex <- (page - 1) * 4 + 1
    endIndex <- min(page * 4, p)
    
    for (j in startIndex:endIndex) {
      price.ts <- x[, j]
      main_title <- if (!is.null(colnames(x))) colnames(x)[j] else paste("Series", j)
      
      plot(price.ts, type = 'l', col = 'blue', xlab = "Time", ylab = ylab, main = main_title)
      
      if (!missing(cpt)) {
        lines(cpt[[j]]$spline.smooth, col = 'red')
        points(cpt[[j]]$cpt.x, cpt[[j]]$cpt.y, col = 'green', pch = 19, cex = 1.5, lwd = 2)
        
        if (plot.all.cpt) {
          for (jj in 1:ncol(x)) {
            if (jj != j) {
              cpt.x <- cpt[[jj]]$cpt.x
              points(cpt.x, cpt[[j]]$spline.fun(cpt.x), col = 'purple', pch = 1, cex = 1.5, lwd = 2)
            }
          }
        }
        
        legend_labels <- c(paste(ylab, "ts"), "smoothed ts", "change point")
        legend_cols <- c("blue", "red", "green")
        legend_lty <- c(1, 1, NA)
        legend_pch <- c(NA, NA, 19)
        
        if (plot.all.cpt) {
          legend_labels <- c(legend_labels, "other series cpt")
          legend_cols <- c(legend_cols, "purple")
          legend_lty <- c(legend_lty, NA)
          legend_pch <- c(legend_pch, 1)
        }
        
        legend("topright", legend = legend_labels, lty = legend_lty, pch = legend_pch, lwd = 2, col = legend_cols)
      }
    }
  }
}

sliding.sd <- function(x, window.size = 15) {
  n <- length(x)
  if (n < window.size) stop("Length of x must be at least window.size.")
  
  # Corrected off-by-one loop boundary and window slicing
  num_windows <- n - window.size + 1
  window.sd <- numeric(num_windows)
  
  for (i in 1:num_windows) {
    startIndex <- i
    endIndex <- i + window.size - 1
    window.sd[i] <- sd(x[startIndex:endIndex], na.rm = TRUE)
  }
  return(window.sd)
}

ccf.matrix <- function(mts) {
  mts <- as.matrix(mts)
  numSeries <- ncol(mts)
  if (numSeries < 2) return(matrix(1, 1, 1))
  
  x <- matrix(0, numSeries, numSeries)
  diag(x) <- 1
  
  for (i in 1:(numSeries - 1)) {
    for (j in (i + 1):numSeries) {
      # Use as.vector() to avoid dimension dropping errors on $acf
      mts.ccf <- as.vector(ccf(mts[, i], mts[, j], plot = FALSE, na.action = na.pass)$acf)
      if (all(is.na(mts.ccf))) {
        x[j, i] <- x[i, j] <- NA
      } else {
        x[j, i] <- x[i, j] <- mts.ccf[which.max(abs(mts.ccf))]
      }
    }
  }
  return(x)
}

ddt.getAllData <- function(symbols) {
  lapply(symbols, function(symbol) {
    url <- paste0('http://datadriventrading.com/mysql_api.php?symbol=', URLencode(symbol), '&mode=Get+All+Data&sqlquery=&output=CSV')
    x <- tryCatch(read.csv(url, stringsAsFactors = FALSE), error = function(e) NULL)
    if (!is.null(x) && "unixTS" %in% names(x)) {
      x <- x[order(x$unixTS), ]
    }
    return(x)
  })
}

ddt.getTodaysData <- function(symbols) {
  lapply(symbols, function(symbol) {
    url <- paste0('http://datadriventrading.com/mysql_api.php?symbol=', URLencode(symbol), '&mode=Get+Todays+Data&sqlquery=&output=CSV')
    x <- tryCatch(read.csv(url, stringsAsFactors = FALSE), error = function(e) NULL)
    return(x)
  })
}
