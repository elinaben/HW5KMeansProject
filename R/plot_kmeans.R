#' Plot k-means results (base R)
#'
#' @param data A 2-column numeric data.frame or matrix (like selectedData()).
#' @param km A kmeans object (has $cluster and $centers).
#' @export
plot_kmeans <- function(data, km) {
  palette(c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3",
            "#FF7F00", "#FFFF33", "#A65628", "#F781BF", "#999999"))

  par(mar = c(5.1, 4.1, 0, 1))

  plot(data,
       col = km$cluster,
       pch = 20, cex = 3)

  points(km$centers, pch = 4, cex = 4, lwd = 4)
}
