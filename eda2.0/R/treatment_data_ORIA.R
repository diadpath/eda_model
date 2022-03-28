# 
# 
# Author: cedric
###############################################################################

#**********************************************************#
#     Downloading init (library & codes necessary)         #
#**********************************************************#
# Data from the deputation

source("EDACCM/init.r")
opebaseedaccm<-new("BaseEda",
		baseODBC="baseODBCccm",
		schema="oria",
		table="operation_op",
		prkey="op_op_id"
		)
ope<-loaddb(opebaseedaccm)@data


###################
# ADAPTED FROM EIDER SCRIPT. CALCULATION AND INTEGRATION OF SIZE STRUCTURE
####################
# read the data from c:/use/Proyectos/2010/MSE/datuak/EDA/Biometriasangulaoria_EA.txt and rename the columns
dat <- read.table (paste(datawd,"/dataEDAccm/oria/","Biometriasanguilaoria_EA.txt",sep=""), header=F)

# I just select the columns I will work with
data <- dat[,c(1,2,3,4)]
names (data) <-  c("id", "pas", "n", "len")
attach(data)    #Just to avoid the use os substrings $ 

#Calculating the number of individuals by sampling code and length range... 
# < 150
len1 <- data[len <150, c("id", "pas", "n", "len")] # Choosing just the data that correspond to this length range.
num1 <- as.data.frame(tapply (len1$n, len1$id, sum))     # Making the data frame...
num1 <- na.omit(num1)   #Putting out the missing values, just to be sure that this dataframe matches with the final one (ORIAEDA.xls)
#write.table(num1, "LD1.txt", sep="\t", col.names=NA)   # I write it on a table
ope[match(rownames(num1),ope$op_op_id),"op_nb150"]<-num1
#  [150-300)
len2 <- data[len>=150 & len<300, c("id", "pas", "n", "len")]
num2 <- as.data.frame(tapply (len2$n, len2$id, sum), rm.na=T)
num2 <- na.omit(num2)
#write.table(num2, "LD2.txt", sep="\t", col.names=NA)
mtch<-match(rownames(num2),ope$op_op_id)
indexna<-!is.na(mtch)
print(paste("missing stations=",rownames(num2)[!indexna]))
ope[mtch[indexna],"op_nb150_300"]<-num2[indexna,1]
# [300-450)
len3 <- data[len>=300 & len<450, c("id", "pas", "n", "len")]
num3 <- as.data.frame(tapply (len3$n, len3$id, sum))
num3 <- na.omit(num3)
mtch<-match(rownames(num3),ope$op_op_id)
indexna<-!is.na(mtch)
print(paste("missing stations=",rownames(num3)[!indexna]))
ope[mtch[indexna],"op_nb300_450"]<-num3[indexna,1]
#write.table(num3, "LD3.txt", sep="\t", col.names=NA)

# [450-600)
len4 <- data[len > 450 & data$len <600, c("id", "pas", "n", "len")]
num4 <- as.data.frame(tapply (len4$n, len4$id, sum))
num4 <- na.omit(num4)
mtch<-match(rownames(num4),ope$op_op_id)
indexna<-!is.na(mtch)
print(paste("missing stations=",rownames(num4)[!indexna]))
ope[mtch[indexna],"op_nb_450_600"]<-num4[indexna,1]
#write.table(num4, "LD4.txt", sep="\t", col.names=NA)

# For individuals len smaller than 150
len5 <- data[len >= 600, c("id", "pas", "n", "len")]
num5 <- as.data.frame(tapply (len5$n, len5$id, sum))
num5 <- na.omit(num5)
mtch<-match(rownames(num5),ope$op_op_id)
indexna<-!is.na(mtch)
print(paste("missing stations=",rownames(num5)[!indexna]))
ope[mtch[indexna],"op_nb_600 "]<-num5[indexna,1]
#write.table(num5, "LD5.txt", sep="\t", col.names=NA)
opebaseedaccm@data<-ope
import_column(opebaseedaccm,"op_nb150",newcolumntype="numeric",display=TRUE)
import_column(opebaseedaccm,"op_nb150_300",newcolumntype="numeric",display=TRUE)
import_column(opebaseedaccm,"op_nb300_450",newcolumntype="numeric",display=TRUE)
import_column(opebaseedaccm,"op_nb_450_600",newcolumntype="numeric",display=TRUE)
import_column(opebaseedaccm,"op_nb_600 ",newcolumntype="numeric",display=TRUE)