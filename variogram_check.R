# How much does the Kriging result depend on the shape of the variogram?
# Run Project1.R first, then source this file in the same R session.
library(sp)
library(gstat)
library(ggplot2)
library(parallel)

trend <- grade_2 ~ Age.at.enrollment + Gender + Course_Group_4 + efficiency

shapes <- list(
  "Gaussian (used)" = v_fit,
  "Exponential"     = fit.variogram(v_emp, vgm(0.15, "Exp", 20, 1.25)),
  "Spherical"       = fit.variogram(v_emp, vgm(0.15, "Sph", 20, 1.25)),
  "Matern"          = fit.variogram(v_emp, vgm(0.15, "Mat", 10, 1.25, kappa = 1))
)

# 10-fold cross-validation with the same folds for every shape
set.seed(101)
fold <- sample(rep(1:10, length.out = nrow(data_spatial_sp)))

cv_error <- function(model) {
  pred <- numeric(nrow(data_spatial_sp))
  for (i in 1:10) {
    test <- fold == i
    pred[test] <- if (is.null(model)) {
      predict(lm(trend, as.data.frame(data_spatial_sp)[!test, ]), as.data.frame(data_spatial_sp)[test, ])
    } else {
      krige(trend, data_spatial_sp[!test, ], data_spatial_sp[test, ], model, debug.level = 0)$var1.pred
    }
  }
  obs <- data_spatial_sp$grade_2
  c(RMSE = sqrt(mean((obs - pred)^2)), R2 = cor(obs, pred)^2)
}

cores <- if (.Platform$OS.type == "unix") 4 else 1
cv <- do.call(rbind, mclapply(c(list("No spatial term" = NULL), shapes), cv_error, mc.cores = cores))

share <- sapply(shapes, function(m) 100 * m$psill[2] / sum(m$psill))
print(cbind(round(cv, 3), spatial_share = c(NA, round(share, 1))))

curves <- do.call(rbind, lapply(names(shapes), function(n)
  cbind(variogramLine(shapes[[n]], maxdist = 46), shape = n)))
curves <- subset(curves, shape != "Spherical")
curves$shape <- factor(curves$shape, c("Gaussian (used)", "Exponential", "Matern"))

p_shapes <- ggplot(curves, aes(dist, gamma)) +
  geom_line(aes(colour = shape, linetype = shape), linewidth = 1.2) +
  geom_point(data = v_emp, size = 2.8, colour = "grey20") +
  scale_colour_manual(values = c("#c2410c", "#2a78d6", "#1a7f4b"), name = NULL) +
  scale_linetype_manual(values = c("solid", "longdash", "twodash"), name = NULL) +
  labs(x = "Distance between students (PC1-PC2 space)", y = "Semivariance") +
  theme_minimal(base_size = 14) +
  theme(legend.position = "top", legend.key.width = unit(1.6, "cm"), panel.grid.minor = element_blank())
ggsave("figures/variogram-shapes.png", p_shapes, width = 8, height = 4.6, dpi = 150, bg = "white")
