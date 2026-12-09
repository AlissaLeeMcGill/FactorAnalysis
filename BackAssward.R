SkiData <- matrix(c(32, 64, 65, 67, 61,37,62,65,59,40,45,43,36,
                    62,34,35,62,46,43,40), nrow = 5, ncol = 4, byrow =TRUE)
Z <- scale(SkiData)
R <- 1/4 * t(Z) %% Z
> colnames(R) <- rownames(R) <- c("COST", "LIFT", "DEPTH", "POWDER")
round(R,3)

cor(SkiData)
r<-cor(SkiData)
library(ackwards)

bassAckward(r, digits=3, nfactors = 1, fm = "pca", scores = "tenBerge",
            adjust=TRUE, plot=TRUE,cut=.3, use = "pairwise", cor = "cor", weight = NULL,
            correct = 0.5)

bassAckward(r, digits=3, nfactors = 2, fm = "pca", rotate = "varimax", scores = "tenBerge",
            adjust=TRUE, plot=TRUE,cut=.3, use = "pairwise", cor = "cor", weight = NULL,
            correct = 0.5)

bassAckward(r, digits=3, nfactors = 3, fm = "pca", rotate = "varimax", scores = "tenBerge",
            adjust=TRUE, plot=TRUE,cut=.3, use = "pairwise", cor = "cor", weight = NULL,
            correct = 0.5)

bassAckward(r, digits=3, nfactors = 2, fm = "pca", rotate = "varimax", scores = "tenBerge",
            adjust=TRUE, plot=TRUE,cut=.3, use = "pairwise", cor = "cor", weight = NULL,
            correct = 0.5)

