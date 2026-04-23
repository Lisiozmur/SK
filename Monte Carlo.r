limit_fun <- function(x) {
  ifelse(x < 1, 3*x,
  ifelse(x < 2, 3,
  ifelse(x < 4, 1.5*x,
  ifelse(x < 7, 6,
  ifelse(x < 10, -x/3 + 25/3,
  ifelse(x <= 11, -5*x + 55, 0))))))
}

simulate_area <- function(samples, show_plot = FALSE, ref_val = NULL) {
  xr <- c(0, 11)
  yr <- c(0, 6)
  
  rect_area <- diff(xr) * diff(yr)
  
  xs <- runif(samples, xr[1], xr[2])
  ys <- runif(samples, yr[1], yr[2])
  
  inside <- ys <= limit_fun(xs)
  est <- mean(inside) * rect_area
  
  if(show_plot) {
    title_txt <- paste0(
      "Pole ≈ ", ref_val,
      " | MC ≈ ", round(est, 4)
    )
    
    plot(xs, ys,
         col = ifelse(inside, "darkblue", "lightgray"),
         pch = 16, cex = 0.3,
         main = title_txt,
         xlab = "X", ylab = "Y")
  }
  
  return(est)
}

set.seed(123)
true_area <- 50.5

error_vec <- replicate(10, abs(true_area - simulate_area(1e6)))

steps <- seq(4000, 200000, by = 4000)

avg_err <- sapply(steps, function(n) {
  mean(replicate(5, abs(true_area - simulate_area(n))))
})

png("wiz_mc_obszar.png", 800, 600)
simulate_area(1e6, show_plot = TRUE, ref_val = true_area)
dev.off()

png("blad_prob.png", 900, 300)

plot.new()
plot.window(xlim = c(0, 12), ylim = c(0, 3))

title(main = "Zestawienie błędów", cex.main = 1.4)

text(1, 2.3, "Próba", font = 2)
text(1, 1.3, "Błąd", font = 2)

segments(0.5, 2.0, 11.5, 2.0, lwd = 2)
segments(0.5, 1.0, 11.5, 1.0, lwd = 2)

for(i in 1:10) {
  x <- i + 1
  
  text(x, 2.3, i)
  text(x, 1.3, format(round(error_vec[i], 6), nsmall = 6))
  
  segments(x - 0.5, 0.8, x - 0.5, 2.5, col = "gray85")
}

rect(0.5, 0.8, 11.5, 2.5, border = "black", lwd = 2)

text(6, 0.4,
     paste("Średnia:", format(round(mean(error_vec), 6), nsmall = 6)),
     font = 2)

dev.off()

png("trend_zbieznosci.png", width = 800, height = 600)

avg_err_clean <- avg_err[is.finite(avg_err)]

if(length(avg_err_clean) == 0) {
  plot.new()
  title(main = "Błąd: brak danych do wykresu")
} else {

  y_max <- max(avg_err_clean)
  if(y_max == 0) y_max <- 1

  plot(steps, avg_err,
       type = "o",
       pch = 16,
       col = "darkgreen",
       lwd = 2,
       ylim = c(0, y_max * 1.1),
       main = "Zbieżność metody Monte Carlo",
       xlab = "Liczba losowań",
       ylab = "Średni błąd")

  grid(col = "gray80", lty = "dotted")
}

dev.off()