# Diagrams: helper functions for drawing population models (base R only).
#
#   source("_diagrams.R")     in a page's setup chunk, then in a chunk with echo=FALSE:
#
#   stock_flow("Moose", "Births", "Deaths")
#   stock_flow("Moose", "Births", "Deaths", in_rate = "Birth rate",
#              out_rate = "Death rate", feedback = TRUE)
#   life_cycle(A, stages = c("Hatchling", "Juvenile", "Adult"))
#
# Suggested chunk sizes: stock_flow fig.width=6.5, fig.height=1.6 (2.6 with rates);
# life_cycle fig.width=7, fig.height=3.5.

# Draw a path (vectors of x and y) that ends in a filled arrowhead.
# Expects a plot made with asp = 1.
arrow_path <- function(x, y, size = 0.12, lwd = 1.5, col = "grey25", lty = 1) {
  n <- length(x)
  from_tip <- sqrt((x - x[n])^2 + (y - y[n])^2)
  base <- max(which(from_tip >= size))          # last point outside the arrowhead
  angle <- atan2(y[n] - y[base], x[n] - x[base])
  base_x <- x[n] - size * cos(angle)
  base_y <- y[n] - size * sin(angle)
  lines(c(x[1:base], base_x), c(y[1:base], base_y), lwd = lwd, col = col, lty = lty, lend = 1)
  polygon(c(x[n], base_x - 0.5 * size * sin(angle), base_x + 0.5 * size * sin(angle)),
          c(y[n], base_y + 0.5 * size * cos(angle), base_y - 0.5 * size * cos(angle)),
          col = col, border = col)
}

# Stock-and-flow diagram with one stock ------------------------------------
#   stock, inflow, outflow : labels; use NULL to leave a flow out
#   in_rate, out_rate      : optional variables (ovals) linked to the flows
#   feedback               : TRUE adds links from the stock to its flows
# Flows are thick solid arrows; links are thin dashed arrows.

stock_flow <- function(stock, inflow = NULL, outflow = NULL,
                       in_rate = NULL, out_rate = NULL, feedback = FALSE,
                       fill = "#DCE9F5", cex = 1.1) {
  old <- par(mar = rep(0.1, 4)); on.exit(par(old))
  low <- if (is.null(in_rate) && is.null(out_rate) && !feedback) -0.9 else -2.7
  plot(NA, xlim = c(0, 10), ylim = c(low, 1), asp = 1, axes = FALSE, ann = FALSE)

  draw_flow <- function(x, label) {
    arrow_path(x, c(0, 0), size = 0.5, lwd = 6, col = "steelblue")
    text(mean(x), 0.3, label, cex = cex, adj = c(0.5, 0))
  }
  draw_rate <- function(x, label) {
    angle <- seq(0, 2 * pi, length.out = 100)
    polygon(x + 1.35 * cos(angle), -2.1 + 0.5 * sin(angle), col = "#FBEBD3", border = "grey40")
    text(x, -2.1, label, cex = cex * 0.9)
    arrow_path(c(x, x), c(-1.6, -0.15), size = 0.22, lty = 2)
  }
  draw_feedback <- function(x_from, x_to) {
    angle <- seq(0, pi, length.out = 60)
    middle <- (x_from + x_to) / 2
    arrow_path(middle + (x_from - middle) * cos(angle),
               seq(-0.75, -0.15, length.out = 60) - 0.7 * sin(angle), size = 0.22, lty = 2)
  }

  if (!is.null(inflow))   draw_flow(c(0.2, 3.5), inflow)
  if (!is.null(outflow))  draw_flow(c(6.5, 9.8), outflow)
  if (!is.null(in_rate))  draw_rate(1.4, in_rate)
  if (!is.null(out_rate)) draw_rate(8.6, out_rate)
  if (feedback && !is.null(inflow))  draw_feedback(4.2, 2.6)
  if (feedback && !is.null(outflow)) draw_feedback(5.8, 7.4)
  rect(3.6, -0.7, 6.4, 0.7, col = fill, border = "grey25", lwd = 1.5)
  text(5, 0, stock, cex = cex, font = 2)
  invisible(NULL)
}

# Life cycle diagram from a transition matrix ------------------------------
#   A      : square matrix, read as in class: FROM the column, TO the row.
#            Numbers, or text for symbols, e.g. "F[3]" is drawn with a subscript.
#            Zeros, NA and "" draw no arrow.
#   stages : names for the stages (default: row or column names of A,
#            or 1, 2, 3...)
# Arrows back to earlier stages (usually births) go over the top; staying in a
# stage is a loop underneath; skipping ahead goes underneath.

life_cycle <- function(A, stages = rownames(A), digits = 3,
                       fill = "#DCE9F5", cex = 0.9) {
  n <- nrow(A)
  stopifnot(n == ncol(A))
  if (is.null(stages)) stages <- colnames(A)
  if (is.null(stages)) stages <- seq_len(n)
  r <- 0.27                                       # circle radius (stages are 1 apart)

  present <- !(is.na(A) | A == "" | A == "0")
  as_label <- function(value) {
    if (is.numeric(value)) format(signif(value, digits), scientific = FALSE) else parse(text = value)
  }
  span <- row(A) - col(A)                         # > 0 forward, < 0 back, 0 stay
  rise <- function(d) 0.12 + 0.24 * abs(d)        # height of a curved arrow
  top <- r + max(0, rise(span[present & span < 0])) + 0.15
  bottom <- -r - max(0.15, if (any(present & span == 0)) 0.5,
                     if (any(present & span > 1)) rise(max(span[present])) + 0.15)

  old <- par(mar = rep(0.1, 4)); on.exit(par(old))
  plot(NA, xlim = c(1 - r - 0.05, n + r + 0.05), ylim = c(bottom, top),
       asp = 1, axes = FALSE, ann = FALSE)
  put_label <- function(x, y, value) {
    label <- as_label(value)
    w <- strwidth(label, cex = cex) / 2 + 0.02
    h <- strheight(label, cex = cex) / 2 + 0.03
    rect(x - w, y - h, x + w, y + h, col = "white", border = NA)
    text(x, y, label, cex = cex)
  }
  angle <- seq(0, pi, length.out = 80)

  labels <- list()                                # drawn last, on top of all arrows
  for (from in seq_len(n)) for (to in seq_len(n)) {
    if (!present[to, from]) next
    d <- to - from
    if (d == 1) {                                 # next stage: straight arrow
      x <- seq(from + r, to - r, length.out = 20); y <- rep(0, 20)
      at <- c(from + 0.5, 0.11)
    } else if (d == 0) {                          # stay: loop underneath
      turn <- seq(0.75 * pi, 2.25 * pi, length.out = 80)
      x <- from + 0.14 * cos(turn); y <- -r - 0.08 + 0.14 * sin(turn)
      at <- c(from, -r - 0.33)
    } else {                                      # births (over) or skips (under)
      side <- if (d < 0) 1 else -1
      lean <- if (d < 0) 0.45 else 0.8            # skips leave room for the loops
      x1 <- from + sign(d) * r * cos(pi / 2 - lean)
      x2 <- to - sign(d) * r * cos(pi / 2 - lean)
      y0 <- side * r * sin(pi / 2 - lean)
      x <- (x1 + x2) / 2 + (x1 - x2) / 2 * cos(angle)
      y <- y0 + side * rise(d) * sin(angle)
      at <- c((x1 + x2) / 2, y0 + side * rise(d))
    }
    arrow_path(x, y, size = if (d == 0) 0.07 else 0.09, col = if (d < 0) "firebrick" else "grey25")
    labels[[length(labels) + 1]] <- list(at = at, value = A[to, from])
  }
  circle <- seq(0, 2 * pi, length.out = 100)
  for (i in seq_len(n)) {
    polygon(i + r * cos(circle), r * sin(circle), col = fill, border = "grey25", lwd = 1.5)
    text(i, 0, stages[i], cex = min(cex, cex * 1.75 * r / strwidth(stages[i], cex = cex)))
  }
  for (l in labels) put_label(l$at[1], l$at[2], l$value)
  invisible(NULL)
}

# Loop of steps -------------------------------------------------------------
#   steps : labels in order, drawn clockwise from the top; "\n" breaks a line
# Suggested chunk size: fig.width=6.5, fig.height=3.6.

step_loop <- function(steps, fill = "#DCE9F5", cex = 0.95) {
  old <- par(mar = rep(0.1, 4)); on.exit(par(old))
  a <- 3.5; b <- 1.9                              # half-width and half-height of the loop
  w <- 1.25; h <- 0.42                            # half-width and half-height of a box
  plot(NA, xlim = c(-1, 1) * (a + w), ylim = c(-1, 1) * (b + h + 0.05),
       asp = 1, axes = FALSE, ann = FALSE)
  n <- length(steps)
  at <- pi / 2 - 2 * pi * (seq_len(n + 1) - 1) / n
  box_x <- a * cos(at); box_y <- b * sin(at)
  outside <- function(x, y, i) abs(x - box_x[i]) > w + 0.08 | abs(y - box_y[i]) > h + 0.08
  for (i in seq_len(n)) {
    angle <- seq(at[i], at[i + 1], length.out = 300)
    x <- a * cos(angle); y <- b * sin(angle)
    keep <- outside(x, y, i) & outside(x, y, i + 1)
    arrow_path(x[keep], y[keep], size = 0.24, lwd = 2.5, col = "steelblue")
  }
  for (i in seq_len(n)) {
    rect(box_x[i] - w, box_y[i] - h, box_x[i] + w, box_y[i] + h,
         col = fill, border = "grey25", lwd = 1.5)
    text(box_x[i], box_y[i], steps[i], cex = cex)
  }
  invisible(NULL)
}
