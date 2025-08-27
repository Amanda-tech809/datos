data("USArrests")
head(USArrests)

library(tidyverse)

sum(is.na(USArrests))
summary(is.na(USArrests))

sum(duplicated(USArrests))

apply(X = USArrests, MARGIN = 2, FUN = mean)
apply(X = USArrests, MARGIN = 2, FUN = var)

pca = prcomp(USArrests,rank = NULL, scale = T,center = T)
summary(pca)
names(pca)
pca$sdev
pca$scale
pca$center
pca$rotation
pca$x



biplot(x = pca, scale = 0, cex = 0.6, col = c("blue4", "brown3"))



pca$sdev^2

prop_varianza = pca$sdev^2 / sum(pca$sdev^2)
prop_varianza



prop_varianza_acum = cumsum(prop_varianza)
prop_varianza_acum

ggplot(data = data.frame(prop_varianza_acum, pc = 1:4),
       aes(x = pc, y = prop_varianza_acum, group = 1)) +
  geom_point() +
  geom_line() +
  geom_label(aes(label = round(prop_varianza_acum,2))) +
  theme_bw() +
  labs(x = "Componente principal",
       y = "Prop. varianza explicada acumulada")

sum(pca$rotation[,1]^2)
sum(pca$rotation[1,]^2)

plot(pca$sdev^2,type="b",pch=20,col="blue")
abline(h=1,lty=3,col="red")

plot(prop_varianza_acum,type="b",pch=20,col="blue")
abline(h=1,lty=3,col="red")

plot(pca)
abline(h=1,lty=3,col="red")

