setwd("C:/Users/khoza001/Documents/R/R baby/Ecology and Evolution/Data_Threshold_Manuscript/Basal cover_thresholds/CoverLightTrees")
data<-read.csv("CoverLightTrees.csv", header = TRUE, sep = ",")

library(ggplot2)
library(gridExtra)
library(writexl)

GroundC ~ x + pmax(0, x - breakpoint)
library(quantreg)


gc_low <- 25   # lower threshold (e.g., where 75% herbs are remains)
gc_high <- 75  # upper threshold (e.g., where 25% herbs remains)




qreg_cover_25 <- rq(GroundC ~ Cover2019, data = data, tau = 0.25)
qreg_cover_75 <- rq(GroundC ~ Cover2019, data = data, tau = 0.75)


qreg_trans_25 <- rq(GroundC ~ Transmit, data = data, tau = 0.25)
qreg_trans_75 <- rq(GroundC ~ Transmit, data = data, tau = 0.75)


qreg_LAI_25 <- rq(GroundC ~ LAI, data = data, tau = 0.25)
qreg_LAI_75 <- rq(GroundC ~ LAI, data = data, tau = 0.75)


get_threshold <- function(model, gc) {
  coef <- coef(model)
  x <- (gc - coef[1]) / coef[2]
  return(round(x, 2))  # round to 2 decimal places
}


thresholds <- data.frame(
  Variable = c("Tree cover", "Tree cover", 
               "Transmittance", "Transmittance", 
               "LAI", "LAI"),
  Quantile = c("0.25", "0.75", "0.25", "0.75", "0.25", "0.75"),
  Threshold_at_25GroundC = c(
    get_threshold(qreg_cover_25, gc_low),
    get_threshold(qreg_cover_75, gc_low),
    get_threshold(qreg_trans_25, gc_low),
    get_threshold(qreg_trans_75, gc_low),
    get_threshold(qreg_LAI_25, gc_low),
    get_threshold(qreg_LAI_75, gc_low)
  ),
  Threshold_at_50GroundC = c(
    get_threshold(qreg_cover_25, gc_high),
    get_threshold(qreg_cover_75, gc_high),
    get_threshold(qreg_trans_25, gc_high),
    get_threshold(qreg_trans_75, gc_high),
    get_threshold(qreg_LAI_25, gc_high),
    get_threshold(qreg_LAI_75, gc_high)
  )
)


print(thresholds)


breaks_cover <- c(19.42, 51.32)
breaks_trans <- c(62.76, 86.56)
breaks_lai <- c(0.14, 0.88)




plot_cover <- ggplot(data, aes(x = Cover2019, y = GroundC)) +
  geom_point(color = "gray20", size = 2, alpha = 0.7) +
  geom_line(data = res_cover$pred_df, aes(x = Cover2019, y = GroundC), color = "darkgreen", size = 1) +
  geom_vline(xintercept = breaks_cover, color = "darkgreen", linetype = "dashed", size = 0.7) +
  scale_y_continuous(limits = c(0, 75)) +
  scale_x_continuous(limits = c(0, 100)) +
  theme_bw() +
  theme(panel.grid = element_blank(),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14)) +
  labs(x = "Woody cover (%)", y = "Basal Cover (%)")

plot_trans <- ggplot(data, aes(x = Transmit, y = GroundC)) +
  geom_point(color = "gray20", size = 2, alpha = 0.7) +
  geom_line(data = res_trans$pred_df, aes(x = Transmit, y = GroundC), color = "darkgreen", size = 1) +
  geom_vline(xintercept = breaks_trans, color = "darkgreen", linetype = "dashed", size = 0.7) +
  scale_y_continuous(limits = c(0, 75)) +
  scale_x_continuous(limits = c(0, 100)) +
  theme_bw() +
  theme(panel.grid = element_blank(),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14)) +
  labs(x = "Light transmittance (%)", y = "Basal Cover (%)")

plot_lai <- ggplot(data, aes(x = LAI, y = GroundC)) +
  geom_point(color = "gray20", size = 2, alpha = 0.7) +
  geom_line(data = res_lai$pred_df, aes(x = LAI, y = GroundC), color = "darkgreen", size = 1) +
  geom_vline(xintercept = breaks_lai, color = "darkgreen", linetype = "dashed", size = 0.7) +
  scale_y_continuous(limits = c(0, 75)) +
  scale_x_continuous(limits = c(0, 2)) +
  theme_bw() +
  theme(panel.grid = element_blank(),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14)) +
  labs(x = "LAI", y = "Basal Cover (%)")


grid.arrange(plot_cover, plot_trans, plot_lai, ncol = 3)


all_slopes <- rbind(res_cover$slope_df, res_trans$slope_df, res_lai$slope_df)
write_xlsx(all_slopes, "threshold_slopes.xlsx")

print("Slopes and intercepts saved to threshold_slopes.xlsx")




############Final for clearer breakpoints


fit_piecewise_continuous <- function(df, xvar, yvar, breaks) {
  b <- sort(breaks)
  x <- df[[xvar]]
  y <- df[[yvar]]
  
  
  H1 <- pmax(0, x - b[1])
  H2 <- pmax(0, x - b[2])
  
  mod <- lm(y ~ x + H1 + H2)
  
  # predictions over full range for a clean straight polyline
  newx <- data.frame(
    x = seq(min(x, na.rm = TRUE), max(x, na.rm = TRUE), length.out = 200)
  )
  newx$H1 <- pmax(0, newx$x - b[1])
  newx$H2 <- pmax(0, newx$x - b[2])
  
  pred <- predict(mod, newdata = newx)
  
  # segment-specific slopes (change in slope after each breakpoint)
  co <- coef(mod)
  s1 <- unname(co["x"])
  s2 <- unname(co["x"] + co["H1"])
  s3 <- unname(co["x"] + co["H1"] + co["H2"])
  
  slope_df <- data.frame(
    Variable    = xvar,
    Segment     = c("Seg1","Seg2","Seg3"),
    Slope       = round(c(s1, s2, s3), 3),
    Break_Lower = c(NA, b[1], b[2]),
    Break_Upper = c(b[1], b[2], NA)
  )
  
  names(newx)[names(newx)=="x"] <- xvar
  pred_df <- cbind(newx[ , xvar, drop = FALSE],
                   setNames(data.frame(pred), yvar))
  
  list(model = mod, pred_df = pred_df, slope_df = slope_df, breaks = b)
}

breaks_cover <- c(19.42, 51.32)
breaks_trans <- c(62.76, 86.56)
breaks_lai   <- c(0.14, 0.88)

res_cover <- fit_piecewise_continuous(data, "Cover2019", "GroundC", breaks_cover)
res_trans <- fit_piecewise_continuous(data, "Transmit",  "GroundC", breaks_trans)
res_lai   <- fit_piecewise_continuous(data, "LAI",       "GroundC", breaks_lai)

library(ggplot2)
library(gridExtra)

plot_cover <- ggplot(data, aes(Cover2019, GroundC)) +
  geom_point(color = "gray20", size = 2, alpha = 0.7) +
  geom_line(data = res_cover$pred_df, color = "darkgreen",
            aes(Cover2019, GroundC), size = 0.7) +
  geom_vline(xintercept = res_cover$breaks, linetype = "dashed", size = 0.7) +
  scale_y_continuous(limits = c(0, 75)) +
  scale_x_continuous(limits = c(0, 100)) +
  theme_bw() +
  theme(panel.grid = element_blank(),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14)) +
  labs(x = "Woody cover (%)", y = "Basal Cover (%)")

plot_trans <- ggplot(data, aes(Transmit, GroundC)) +
  geom_point(color = "gray20", size = 2, alpha = 0.7) +
  geom_line(data = res_trans$pred_df, color = "darkgreen",
            aes(Transmit, GroundC), size = 0.7) +
  geom_vline(xintercept = res_trans$breaks, linetype = "dashed", size = 0.7) +
  scale_y_continuous(limits = c(0, 75)) +
  scale_x_continuous(limits = c(0, 100)) +
  theme_bw() +
  theme(panel.grid = element_blank(),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14)) +
  labs(x = "Light transmittance (%)", y = "Basal Cover (%)")

plot_lai <- ggplot(data, aes(LAI, GroundC)) +
  geom_point(color = "gray20", size = 2, alpha = 0.7) +
  geom_line(data = res_lai$pred_df, color = "darkgreen",
            aes(LAI, GroundC), size = 0.7) +
  geom_vline(xintercept = res_lai$breaks, linetype = "dashed", size = 0.7) +
  scale_y_continuous(limits = c(0, 75)) +
  scale_x_continuous(limits = c(0, 2)) +
  theme_bw() +
  theme(panel.grid = element_blank(),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14)) +
  labs(x = "LAI", y = "Basal Cover (%)")

grid.arrange(plot_cover, plot_trans, plot_lai, ncol = 3)


all_slopes <- rbind(res_cover$slope_df, res_trans$slope_df, res_lai$slope_df)


#For figure six diagram illustration

ggplot(data, aes(x = Cover2019, y = GroundC)) +
  geom_line(data = res_cover$pred_df, aes(x = Cover2019, y = GroundC), color = "black", size = 1) +
  geom_vline(xintercept = breaks_cover, color = "darkgrey", linetype = "dashed", size = 0.7) +
  scale_y_continuous(limits = c(0, 100)) +
  scale_x_continuous(limits = c(0, 100)) +
  theme_bw() +
  theme(panel.grid = element_blank(),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14)) +
  labs(x = "Woody cover (%)", y = "Basal Cover (%)")





