#Biblioteke
library(aweSOM)

#ubacivanje podataka
setwd("D:/Doktorske Studije/Dragana")
data1 =read.csv("biljke1.csv")

#obrada podataka
train.data <- data1[, c("N", "P", "K", "Temperature", "Humidity","PH","Rainfall")]
train.data <- scale(train.data)
summary(train.data)

#Samoorganizujuce mape
set.seed(2024)
init <- somInit(train.data, 4, 4)
iris.som <- kohonen::som(train.data, grid = kohonen::somgrid(4, 4, "hexagonal"), 
                         rlen = 100, alpha = c(0.05, 0.01), radius = c(2.65,-2.65), 
                         dist.fcts = "sumofsquares", init = init)
somQuality(iris.som, train.data)

#Superklase i priprema za plotovanje

superclust_pam <- cluster::pam(iris.som$codes[[1]], 3)
superclasses_pam <- superclust_pam$clustering
superclust_hclust <- hclust(dist(iris.som$codes[[1]]), "complete")
superclasses_hclust <- cutree(superclust_hclust, 3)

#Plotovanje
aweSOMplot(som = iris.som, type = "Cloud", data = train.data, 
           variables = c("N", "P", "K", "Temperature", "Humidity","PH","Rainfall"), 
           superclass = superclasses_pam)
aweSOMplot(som = iris.som, type = "Hitmap", superclass = superclasses_pam)
aweSOMplot(som = iris.som, type = "UMatrix", superclass = superclasses_pam)
aweSOMsmoothdist(iris.som)
aweSOMplot(som = iris.som, type = "Circular", data = data1, 
           variables = c("N", "P", "K", "Temperature", "Humidity","PH","Rainfall"), 
           superclass = superclasses_pam)
aweSOMplot(som = iris.som, type = "Barplot", data1, 
           variables = c("N", "P", "K", "Temperature", "Humidity","PH","Rainfall"), 
           superclass = superclasses_pam, 
           values = "prototypes")           
aweSOMplot(som = iris.som, type = "Boxplot", data1, 
           variables = c("N", "P", "K", "Temperature", "Humidity","PH","Rainfall"),
           superclass = superclasses_pam, 
           scales = "same")
aweSOMplot(som = iris.som, type = "Line", data = data1, 
           variables = c("N", "P", "K", "Temperature", "Humidity","PH","Rainfall"), 
           superclass = superclasses_pam, 
           values = "median")
aweSOMplot(som = iris.som, type = "Radar", data = data1, 
           variables = c("N", "P", "K", "Temperature", "Humidity","PH","Rainfall"), 
           superclass = superclasses_pam)
aweSOMplot(som = iris.som, type = "Color", data = data1, 
           variables = "PH", superclass = superclasses_pam)
aweSOMplot(som = iris.som, type = "CatBarplot", data = data1, 
           variables = "Crop", superclass = superclasses_pam)
aweSOMplot(som = iris.som, type = "Pie", data = data1, variables = "Crop", 
           superclass = superclasses_pam)
aweSOMscreeplot(som = iris.som, method = "pam", nclass = 3)
aweSOMsilhouette(iris.som, superclasses_pam)
aweSOMdendrogram(clust = superclust_hclust, nclass = 3)

