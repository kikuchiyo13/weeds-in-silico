# anisotropy: semi-variogram
library(gstat)
library(sp)

kkw3_1_v <- read.table("clipboard", header = T)
head(kkw3_1_v)
class(kkw3_1_v)
coordinates(kkw3_1_v) <- ~X+Y
class(kkw3_1_v)

# 1st submission
kkw3_1_vario_24_3_dir <- variogram(area_24_3 ~ 1, 
                                   data = kkw3_1_v,
                                   alpha = c(0, 90))
kkw3_1_vario_24_3_dir
summary(kkw3_1_vario_24_3_dir)
plot(kkw3_1_vario_24_3_dir, pch = 19, col = 1,
     xlab = "Distance", ylab = "Semivariance")
kkw3_1_vario_24_3_dir_model <- vgm(psill=25, model="Sph", range=3.5, nugget=0.5)
plot(kkw3_1_vario_24_3_dir, kkw3_1_vario_24_3_dir_model)

kkw3_1_vario_24_3_dir_fit <- fit.variogram(kkw3_1_vario_24_3_dir,
                                           model = vgm(psill = 0.00010, 
                                                       model = "Sph", 
                                                       range = 3.5, 
                                                       nugget = 0.5))
kkw3_1_vario_24_3_dir_fit
summary(kkw3_1_vario_24_3_dir_fit)
plot(kkw3_1_vario_24_3_dir, kkw3_1_vario_24_3_dir_fit)

kkw3_1_vario_24_3_dir_00 <- kkw3_1_vario_24_3_dir[1:14, ]
kkw3_1_vario_24_3_dir_90 <- kkw3_1_vario_24_3_dir[15:28, ]
kkw3_1_vario_24_3_dir_00_fit <- fit.variogram(kkw3_1_vario_24_3_dir_00,
                                              model = vgm(psill = 0.00010, 
                                                          model = "Sph", 
                                                          range = 3.5, 
                                                          nugget = 0.5))
kkw3_1_vario_24_3_dir_00_fit
summary(kkw3_1_vario_24_3_dir_00_fit)
kkw3_1_vario_24_3_dir_90_fit <- fit.variogram(kkw3_1_vario_24_3_dir_90,
                                              model = vgm(psill = 0.00010, 
                                                          model = "Sph", 
                                                          range = 3.5, 
                                                          nugget = 0.5))
kkw3_1_vario_24_3_dir_90_fit
summary(kkw3_1_vario_24_3_dir_90_fit)

# cressie = TRUE; cloud = TRUE;
kkw3_1_vario_24_3_dir_ch <- variogram(area_24_3 ~ 1, 
                                      data = kkw3_1_v,
                                      alpha = c(0, 90),
                                      cressie = TRUE)
kkw3_1_vario_24_3_dir_ch
summary(kkw3_1_vario_24_3_dir_ch)
plot(kkw3_1_vario_24_3_dir_ch, pch = 19, col = 1,
     xlab = "Distance", ylab = "Semivariance")
kkw3_1_vario_24_3_dir_model <- vgm(psill=25, model="Sph", range=3.5, nugget=0.5)
plot(kkw3_1_vario_24_3_dir, kkw3_1_vario_24_3_dir_model)

kkw3_1_vario_24_3_dir_fit <- fit.variogram(kkw3_1_vario_24_3_dir,
                                           model = vgm(psill = 0.00010, 
                                                       model = "Sph", 
                                                       range = 3.5, 
                                                       nugget = 0.5))
kkw3_1_vario_24_3_dir_fit
summary(kkw3_1_vario_24_3_dir_fit)
plot(kkw3_1_vario_24_3_dir, kkw3_1_vario_24_3_dir_fit)

kkw3_1_vario_24_3_dir_00 <- kkw3_1_vario_24_3_dir[1:14, ]
kkw3_1_vario_24_3_dir_90 <- kkw3_1_vario_24_3_dir[15:28, ]
kkw3_1_vario_24_3_dir_00_fit <- fit.variogram(kkw3_1_vario_24_3_dir_00,
                                              model = vgm(psill = 0.00010, 
                                                          model = "Sph", 
                                                          range = 3.5, 
                                                          nugget = 0.5))
kkw3_1_vario_24_3_dir_00_fit
summary(kkw3_1_vario_24_3_dir_00_fit)
kkw3_1_vario_24_3_dir_90_fit <- fit.variogram(kkw3_1_vario_24_3_dir_90,
                                              model = vgm(psill = 0.00010, 
                                                          model = "Sph", 
                                                          range = 3.5, 
                                                          nugget = 0.5))
kkw3_1_vario_24_3_dir_90_fit
summary(kkw3_1_vario_24_3_dir_90_fit)

# confidence interval 
library(gstat)
library(sp)

B <- 1000
boot_list_24_3 <- list()

set.seed(123)
for(i in 1:B) {
  d_boot <- kkw3_1_v[sample(nrow(kkw3_1_v), replace = TRUE), ]
  v_tmp_24_3 <- variogram(area_24_3 ~ 1, data = d_boot, alpha = c(0, 90), cressie = TRUE)
  v_tmp_24_3$iter <- i
  boot_list_24_3[[i]] <- v_tmp_24_3
}

boot_res_24_3 <- do.call(rbind, boot_list_24_3)

library(dplyr)
conf_intervals_24_3 <- boot_res_24_3 %>%
  group_by(dir.hor, dist) %>%
  summarize(
    low  = quantile(gamma, 0.025, na.rm = TRUE),
    high = quantile(gamma, 0.975, na.rm = TRUE),
    mean = mean(gamma, na.rm = TRUE),
    .groups = 'drop'
  )

# visualization
library(ggplot2)
library(scales)

conf_intervals_24_3$dir.hor <- as.factor(conf_intervals_24_3$dir.hor)

ggplot(conf_intervals_24_3, aes(x = dist, y = mean, color = dir.hor, fill = dir.hor)) +
  geom_ribbon(aes(ymin = low, ymax = high), alpha = 0.2, color = NA) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  labs(
    x = "Lag Distance",
    y = "Semivariance",
    color = "Direction (degrees)",
    fill = "Direction (degrees)"
  ) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    text = element_text(size = 12),
    panel.grid.minor = element_blank()
  ) +
  expand_limits(y = 0) +
  scale_y_continuous(labels = label_number(accuracy = 0.01))
