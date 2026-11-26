#Call devtools package
library(devtools)

#Set working directory
WD <- "C:/Users/yunch/Desktop/UF Epi PhD/Fall 2026/PHC 6099/Project"
setwd(WD)

#Create package
create_package("ANOVAKWFct", open = FALSE)
WD2 <- "C:/Users/yunch/Desktop/UF Epi PhD/Fall 2026/PHC 6099/Project/ANOVAKWFct"
setwd(WD2)

#Clean up code
library(formatR)
tidy_dir("R")

#Generate R documentation
document()

#Prepare external data iris for use with package
use_data(iris)

#Generate external data set documentation
use_r("iris")

#Create test functions
use_testthat()

#Perform test
test()

#Browse vignettes
browseVignettes()

#Create vignette
use_vignette("DanKW")

#Turn build_vignettes on when installing package
install(build_vignettes = TRUE)

#Check package
check()