# Install packages (only once)
install.packages("rsm")
install.packages("tiff")
install.packages("ggplot2")

# Load libraries
library(rsm)
library(tiff)
library(ggplot2)
library(readr)

#------------------------------------------------------------
# Generate Central Composite Design (CCD)
#------------------------------------------------------------

ccd_design_1 <- ccd(
  basis = ~ X1 + X2 + X3,                # Number of factors
  n0 = c(3,3),           # Center points (cube, star)
  alpha = "rotatable",   # Rotatable CCD
  randomize = FALSE
)

head(as.data.frame(ccd_design_1))
View(ccd_design_1)
# Save design
write_csv(as.data.frame(ccd_design_1), "ccd_design.csv")

#------------------------------------------------------------
# Generate CCD with actual factor levels
#------------------------------------------------------------

ccd_design_2 <- ccd(
  basis = ~ X1 + X2 + X3,
  n0 = c(3,3),
  alpha = "rotatable",
  randomize = FALSE,
  
  coding = list(
    X1 ~ (Temperature - 3)/2,
    X2 ~ (Power - 40)/20,
    X3 ~ (Time - 60)/100
  )
)

head(ccd_design_2)

#------------------------------------------------------------
# Read experimental results
#------------------------------------------------------------

yield_data <- read_csv("ccd_run_1.csv")

head(yield_data)
View(yield_data)

#------------------------------------------------------------
# Fit second-order response surface model
#------------------------------------------------------------

yield_model <- rsm(
  Yield ~ SO(X1, X2, X3),
  data = yield_data
)

summary(yield_model)

#------------------------------------------------------------
# ANOVA
#------------------------------------------------------------

anova(yield_model)

#------------------------------------------------------------
# Contour plots
#------------------------------------------------------------

par(mfrow = c(2,3))

contour(
  yield_model,
  ~ X1 + X2 + X3,
  image = TRUE
)

#------------------------------------------------------------
# 3D Response Surface plots
#------------------------------------------------------------

par(mfrow = c(2,3))

persp(
  yield_model,
  ~ X1 + X2 + X3,
  col = topo.colors(100),
  contours = "colors"
)

#------------------------------------------------------------
# Regression coefficients
#------------------------------------------------------------

effects <- summary(yield_model)$coefficients[-1,1]
names(effects) <- rownames(summary(yield_model)$coefficients)[-1]

effects

#------------------------------------------------------------
# Diagnostic plots
#------------------------------------------------------------

par(mfrow = c(2,2))
plot(yield_model)

#------------------------------------------------------------
# Stationary point (predicted optimum)
#------------------------------------------------------------

canonical(yield_model)

#------------------------------------------------------------
# Predicted optimum
#------------------------------------------------------------

steepest(yield_model)

#------------------------------------------------------------
# Prediction example
#------------------------------------------------------------

predict(
  yield_model,
  newdata = data.frame(
    X1 = 0,
    X2 = 0,
    X3 = 0
  )
)