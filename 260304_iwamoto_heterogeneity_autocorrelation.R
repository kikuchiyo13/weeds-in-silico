# library
library(sf)
library(tidyverse)
library(spdep)
library(ggplot2)
library(MASS)
library(gstat)
library(geoR)

library(gstat)
library(sp)
library(vegan)

# histogram
## percent
hist(kkw3_1$X22_polyg_1)
hist(kkw3_1$X22_polyg_3)
hist(kkw3_1$X22_polyg_5)

hist(kkw3_1$X22_polyg_1, main = "1m x 1m grid, June 25 2022", 
     xlab = "Ratio of the area covered with weeds (%)", ylab = "Frequency")
hist(kkw3_1$X22_polyg_3, main = "1m x 1m grid, July 10 2022", 
     xlab = "Ratio of the area covered with weeds (%)", ylab = "Frequency")
hist(kkw3_1$X22_polyg_5, main = "1m x 1m grid, July 23 2022", 
     xlab = "Ratio of the area covered with weeds (%)", ylab = "Frequency")

hist(kkw3_1$X23_polyg_1, main = "1m x 1m grid, June 24 2023", 
     xlab = "Ratio of the area covered with weeds (%)", ylab = "Frequency")
hist(kkw3_1$X23_polyg_3, main = "1m x 1m grid, July 07 2023", 
     xlab = "Ratio of the area covered with weeds (%)", ylab = "Frequency")
hist(kkw3_1$X23_polyg_5, main = "1m x 1m grid, July 22 2023", 
     xlab = "Ratio of the area covered with weeds (%)", ylab = "Frequency")

hist(kkw3_1$X24_polyg_1, main = "1m x 1m grid, June 22 2024", 
     xlab = "Ratio of the area covered with weeds (%)", ylab = "Frequency")
hist(kkw3_1$X24_polyg_3, main = "1m x 1m grid, July 06 2024", 
     xlab = "Ratio of the area covered with weeds (%)", ylab = "Frequency")
hist(kkw3_1$X24_polyg_5, main = "1m x 1m grid, July 20 2024", 
     xlab = "Ratio of the area covered with weeds (%)", ylab = "Frequency")

boxplot(kkw3_1$X22_polyg_1, kkw3_1$X22_polyg_3, kkw3_1$X22_polyg_5,
        main = "1m x 1m grid, 2022", ylim = c(0, 100),
        names = c("June 25", "July 10", "July 23"), ylab = "Ratio of the area covered with weeds (%)")
boxplot(kkw3_1$X23_polyg_1, kkw3_1$X23_polyg_3, kkw3_1$X23_polyg_5,
        main = "1m x 1m grid, 2023", ylim = c(0, 100),
        names = c("June 24", "July 07", "July 22"), ylab = "Ratio of the area covered with weeds (%)")
boxplot(kkw3_1$X24_polyg_1, kkw3_1$X24_polyg_3, kkw3_1$X24_polyg_5,
        main = "1m x 1m grid, 2024", ylim = c(0, 100),
        names = c("June 22", "July 06", "July 20"), ylab = "Ratio of the area covered with weeds (%)")

## absolute area
hist(kkw3_2$X22_polygon)
hist(kkw3_2$X22_polyg_2)
hist(kkw3_2$X22_polyg_4)

# Gamma distribution
MASS::fitdistr(kkw3_2$X22_polyg_3, "gamma")
ks.test(kkw3_2$X22_polyg_3, "pgamma", 
        shape = 2.2503419, rate = 0.4042790)
shapiro.test(kkw3_2$X22_polyg_3)

# Beta distribution
MASS::fitdistr(kkw3_2$X22_polyg_3, "beta")
ks.test(kkw3_2$X22_polyg_3, "pbeta", 
        a = 2.2503419, b = 0.4042790)
shapiro.test(kkw3_2$X22_polyg_3)

# GISA: Moran's I statistics package: spdep
moran.test(kkw3_1$X24_polygon, nb2listw(kkw3_1_tri_nb, style="W"))
moran.test(kkw3_1$X24_polyg_2, nb2listw(kkw3_1_tri_nb, style="W"))
moran.test(kkw3_1$X24_polyg_4, nb2listw(kkw3_1_tri_nb, style="W"))

moran.test(kkw3_2$X24_polygon, nb2listw(kkw3_2_tri_nb, style="W"))
moran.test(kkw3_2$X24_polyg_2, nb2listw(kkw3_2_tri_nb, style="W"))
moran.test(kkw3_2$X24_polyg_4, nb2listw(kkw3_2_tri_nb, style="W"))

moran.test(kkw3_4$X24_polygon, nb2listw(kkw3_4_tri_nb, style="W"))
moran.test(kkw3_4$X24_polyg_2, nb2listw(kkw3_4_tri_nb, style="W"))
moran.test(kkw3_4$X24_polyg_4, nb2listw(kkw3_4_tri_nb, style="W"))

# weight
kkw3_4_tri_nb <- sf::st_coordinates(st_centroid(kkw3_4)) %>%
  spdep::tri2nb()

# LISA: Local Moran's I statistics
kkw3_1_24_1_lmp <- localmoran_perm(kkw3_1$X24_polygon, nb2listw(kkw3_1_tri_nb, style="W"))
write.csv(kkw3_1_24_1_lmp, file="kkw3_1_24_1_lmp.csv")
kkw3_1_24_2_lmp <- localmoran_perm(kkw3_1$X24_polyg_2, nb2listw(kkw3_1_tri_nb, style="W"))
write.csv(kkw3_1_24_2_lmp, file="kkw3_1_24_2_lmp.csv")
kkw3_1_24_3_lmp <- localmoran_perm(kkw3_1$X24_polyg_4, nb2listw(kkw3_1_tri_nb, style="W"))
write.csv(kkw3_1_24_3_lmp, file="kkw3_1_24_3_lmp.csv")

kkw3_2_24_1_lmp <- localmoran_perm(kkw3_2$X24_polygon, nb2listw(kkw3_2_tri_nb, style="W"))
write.csv(kkw3_2_24_1_lmp, file="kkw3_2_24_1_lmp.csv")
kkw3_2_24_2_lmp <- localmoran_perm(kkw3_2$X24_polyg_2, nb2listw(kkw3_2_tri_nb, style="W"))
write.csv(kkw3_2_24_2_lmp, file="kkw3_2_24_2_lmp.csv")
kkw3_2_24_3_lmp <- localmoran_perm(kkw3_2$X24_polyg_4, nb2listw(kkw3_2_tri_nb, style="W"))
write.csv(kkw3_2_24_3_lmp, file="kkw3_2_24_3_lmp.csv")

kkw3_4_24_1_lmp <- localmoran_perm(kkw3_4$X24_polygon, nb2listw(kkw3_4_tri_nb, style="W"))
write.csv(kkw3_4_24_1_lmp, file="kkw3_4_24_1_lmp.csv")
kkw3_4_24_2_lmp <- localmoran_perm(kkw3_4$X24_polyg_2, nb2listw(kkw3_4_tri_nb, style="W"))
write.csv(kkw3_4_24_2_lmp, file="kkw3_4_24_2_lmp.csv")
kkw3_4_24_3_lmp <- localmoran_perm(kkw3_4$X24_polyg_4, nb2listw(kkw3_4_tri_nb, style="W"))
write.csv(kkw3_4_24_3_lmp, file="kkw3_4_24_3_lmp.csv")

# LISA: Getis-Ord's G statistics
library(spdep)
kkw3_1_24_1_lg <- localG(kkw3_1$X24_polygon, nb2listw(kkw3_1_tri_nb, style="W"))
write.csv(kkw3_1_24_1_lg[1:288], file="kkw3_1_24_1_lg.csv")
kkw3_1_24_2_lg <- localG(kkw3_1$X24_polyg_2, nb2listw(kkw3_1_tri_nb, style="W"))
write.csv(kkw3_1_24_2_lg[1:288], file="kkw3_1_24_2_lg.csv")
kkw3_1_24_3_lg <- localG(kkw3_1$X24_polyg_4, nb2listw(kkw3_1_tri_nb, style="W"))
write.csv(kkw3_1_24_3_lg[1:288], file="kkw3_1_24_3_lg.csv")

kkw3_2_24_1_lg <- localG(kkw3_2$X24_polygon, nb2listw(kkw3_2_tri_nb, style="W"))
write.csv(kkw3_2_24_1_lg[1:72], file="kkw3_2_24_1_lg.csv")
kkw3_2_24_2_lg <- localG(kkw3_2$X24_polyg_2, nb2listw(kkw3_2_tri_nb, style="W"))
write.csv(kkw3_2_24_2_lg[1:72], file="kkw3_2_24_2_lg.csv")
kkw3_2_24_3_lg <- localG(kkw3_2$X24_polyg_4, nb2listw(kkw3_2_tri_nb, style="W"))
write.csv(kkw3_2_24_3_lg[1:72], file="kkw3_2_24_3_lg.csv")

kkw3_4_24_1_lg <- localG(kkw3_4$X24_polygon, nb2listw(kkw3_4_tri_nb, style="W"))
write.csv(kkw3_4_24_1_lg[1:18], file="kkw3_4_24_1_lg.csv")
kkw3_4_24_2_lg <- localG(kkw3_4$X24_polyg_2, nb2listw(kkw3_4_tri_nb, style="W"))
write.csv(kkw3_4_24_2_lg[1:18], file="kkw3_4_24_2_lg.csv")
kkw3_4_24_3_lg <- localG(kkw3_4$X24_polyg_4, nb2listw(kkw3_4_tri_nb, style="W"))
write.csv(kkw3_4_24_3_lg[1:18], file="kkw3_4_24_3_lg.csv")
