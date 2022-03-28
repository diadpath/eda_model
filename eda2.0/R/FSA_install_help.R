# EDA2.0 
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand
###############################################################################

# load with R2.12.

# Find out what is already installed on the local computer
# Find out what is already installed on the local computer
installed <- library()$results[,"Package"]

# Find out what FSA needs that is not already installed
FSA.depend <- c("gtools","relax","multcomp","Hmisc","nlstools","plotrix","knitr","quantreg","reshape","tcltk","TeachingDemos")
FSA.dep.log <- FSA.depend %in% installed
FSA.need <- FSA.depend[!FSA.dep.log]

# Find out what NCStats needs that is not already installed
NCStats.depend <- c("car","gplots","gdata","Hmisc","plotrix","sciplot","tcltk","TeachingDemos")
NCStats.dep.log <- NCStats.depend %in% installed
NCStats.need <- NCStats.depend[!NCStats.dep.log]

## Install all packages from CRAN that are needed (be on the lookout for choosing a mirror)
All.need <- c(FSA.need,NCStats.need)
if (length(All.need)>0) {
	chooseCRANmirror()
	install.packages(All.need)
}

## Install FSA (and the FSAdata and NCStats dependencies) from RForge.net
install.packages("NCStats",,"http://www.rforge.net/",type="source")
install.packages("FSAdata",,"http://www.rforge.net/",type="source")
install.packages("FSA",,"http://www.rforge.net/",type="source")


