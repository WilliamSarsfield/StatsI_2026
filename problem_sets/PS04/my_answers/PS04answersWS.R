#####################
# load libraries
# set wd
# clear global .envir
#####################

# remove objects
rm(list=ls())
# detach all libraries
detachAllPackages <- function() {
  basic.packages <- c("package:stats", "package:graphics", "package:grDevices", "package:utils", "package:datasets", "package:methods", "package:base")
  package.list <- search()[ifelse(unlist(gregexpr("package:", search()))==1, TRUE, FALSE)]
  package.list <- setdiff(package.list, basic.packages)
  if (length(package.list)>0)  for (package in package.list) detach(package,  character.only=TRUE)
}
detachAllPackages()

# load libraries
pkgTest <- function(pkg){
  new.pkg <- pkg[!(pkg %in% installed.packages()[,  "Package"])]
  if (length(new.pkg)) 
    install.packages(new.pkg,  dependencies = TRUE)
  sapply(pkg,  require,  character.only = TRUE)
}

# here is where you load any necessary packages
# ex: stringr
lapply(c("car"),  pkgTest)

# set wd for current folder
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
install.packages("car")
library(car)
data("Prestige")
help("Prestige")

#Part 1
Prestige$professional <- ifelse(Prestige$type == "prof", 1, 0)
Prestige
na.omit(Prestige)


#part 2
ModelInteraction <- lm(Prestige$prestige ~ Prestige$professional + Prestige$income + Prestige$income * Prestige$professional)
#Part 3
library(stargazer)
stargazer(LinearModel)
stargazer(ModelInteraction)





















#Part 2
TStat <-  .042/.016
PvalueforQ1 <- 2 * pt(abs(TStat), 131 - 2, lower.tail = F) 
cat("The P-Value is:", PvalueforQ1)


TStatpt2 <-  .042/.013
PvalueforQ2 <- 2 * pt(abs(TStatpt2), 131 - 2, lower.tail = F) 
cat("The P-Value is:", PvalueforQ2)

