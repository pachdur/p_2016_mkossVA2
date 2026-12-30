####################################^^^^^^^^^^^^^^^^^^^^^^^^^^^^###########################################
####################################     Hoffmann La ROCHE      ###########################################
####################################----------------------------###########################################
#***!                                                                                                   !*#
#***! Project:      mKoss                                                                               !*#
#***!                                                                                                   !*#
#***! Directory:    "./mKoss"                                                                           !*#
#***!                                                                                                   !*#
#***! Program:      Distribitions_2_1_1.R                                                               !*#
#***!                                                                                                   !*#
#***! Programmer:   Paolo Piraino                                                                       !*#
#***!                                                                                                   !*#
#***! Description:  Descriptive analysis                                                                !*#
#***!                                                                                                   !*#
#***!                                                                                                   !*#
#***! Input:        /                .Rdata                                                             !*#          
#***!                                                                                                   !*#
#***! Output:       /                                                                                   !*#
#***!		                                                                                                !*#
#***! Created:      01/12/2015                                                                          !*#
#***! Modified:     04/02/2016 	                                                                        !*#
#***! Validated: 		---                                                                                 !*#
#***!                                                                                                   !*#
####################################----------------------------###########################################
####################################   Pvalue Research S.R.L.   ###########################################
####################################vvvvvvvvvvvvvvvvvvvvvvvvvvvv###########################################

rm(list = ls())

library("ggplot2")
library("agricolae")
library("beeswarm")
library("RColorBrewer")
library("scales")


load(file="mk2015.Rdata")
##load(file="./data/derived/mk2015.Rdata")

library(openxlsx)
write.

ABset <- subset(set_ABC_ads, !set_ABC_ads$NAT.AQU.Humor.PDR %in% "AQU")
ABset$Disease_count <-  ABset$Disease




require(VIM)
require(ReporteRs)
require(plyr)


organz <- do.call(order, ABset[, c("Disease", "Subdiagnose", "RVO_subtypes", "DME")])

plotFunc<- function(){
  par(mar=c(10,5,2,2))
  matrixplot(x=ABset[organz,  c("Disease", BMKs[[bk]])], main = names(BMKs)[bk], axes = F, ylab="")
  axis(1, at = 1:length(c("Disease", BMKs[[bk]])), labels = c("Disease", BMKs[[bk]]), las=2, lwd = 0 )
  axis(2, at = c(1, 28, 179, 231, 278)+15, labels=levels(ABset$Disease), las=2, lwd=0, hadj = 0)
  
}


miss_prc <- function(x) {
  NAs = sum(is.na(x))
  NA_prc = sum(is.na(x))/(length(x))*100
  #return(paste0(NAs, " (", round(NA_prc, 1), "%)"))
  return(round(NA_prc, 0))
  }




doc = pptx( )
#slide.layouts(doc)

for (bk in seq_along(BMKs)) {
  
  
  tabella <- FlexTable(data=ddply(ABset, .(Disease ), colwise(miss_prc,  BMKs[[bk]])))
  

doc <- addSlide(doc, "Two Content")
doc <- addTitle(doc, names(BMKs)[bk])
doc <- addPlot(doc, fun=plotFunc, vector.graphic=F )
doc <- addFlexTable( doc, tabella ) 

}

writeDoc(doc, "Missing_matrixes_new.pptx" )







  
  pdf(paste("pdf/LPAs_BYdisease.pdf",sep=""))
  
  for (bmk in LPAs) { 
    
    krusk <- kruskal(ABset[,bmk],  ABset$Disease, console=F)
    ktest <- krusk$groups
    beeswarm(ABset[,bmk] ~ Disease, data=ABset, pch=21, ylab=bmk,
             bg=( brewer.pal(5, "Set3")), method="center", log=T)
    bxplot(ABset[,bmk] ~ Disease, data=ABset, add = TRUE, col=rgb(0, 0, 0, alpha=.5))
    mtext(at=c(1.2:5.2), side=1, line=0.1,ktest$M[match(levels(ABset$Disease), gsub("\\s","", ktest$trt))])
    mtext(side=3, text=bquote(italic("Kruskal-Wallis p="* .(round(krusk$statistics$p.chisq,3)))~
                                "letters refer to multiple comparison ("*Tukey[alpha~0.05]*")"))
  } 
  
  dev.off()
  

  
  
  
  pdf(paste("pdf/LPCs_BYdisease.pdf",sep=""))
  
  for (bmk in LPCs) { 
    
    krusk <- kruskal(ABset[,bmk],  ABset$Disease, console=F)
    ktest <- krusk$groups
    beeswarm(ABset[,bmk] ~ Disease, data=ABset, pch=21, ylab=bmk,
             bg=( brewer.pal(5, "Set3")), method="center", log=T)
    bxplot(ABset[,bmk] ~ Disease, data=ABset, add = TRUE, col=rgb(0, 0, 0, alpha=.5))
    mtext(at=c(1.2:5.2), side=1, line=0.1,ktest$M[match(levels(ABset$Disease), gsub("\\s","", ktest$trt))])
    mtext(side=3, text=bquote(italic("Kruskal-Wallis p="* .(round(krusk$statistics$p.chisq,3)))~
                                "letters refer to multiple comparison ("*Tukey[alpha~0.05]*")"))
  } 
  
  dev.off()
  
  
  pdf(paste("pdf/ATXs_BYdisease.pdf",sep=""))
  
  for (bmk in ATXs) { 
    
    krusk <- kruskal(ABset[,bmk],  ABset$Disease, console=F)
    ktest <- krusk$groups
    beeswarm(ABset[,bmk] ~ Disease, data=ABset, pch=21, ylab=bmk,
             bg=( brewer.pal(5, "Set3")), method="center", log=T)
    bxplot(ABset[,bmk] ~ Disease, data=ABset, add = TRUE, col=rgb(0, 0, 0, alpha=.5))
    mtext(at=c(1.2:5.2), side=1, line=0.1,ktest$M[match(levels(ABset$Disease), gsub("\\s","", ktest$trt))])
    mtext(side=3, text=bquote(italic("Kruskal-Wallis p="* .(round(krusk$statistics$p.chisq,3)))~
                                "letters refer to multiple comparison ("*Tukey[alpha~0.05]*")"))
  } 
  
  dev.off()
  
 
  
   pdf(paste("pdf/Cytokines_BYdisease.pdf",sep=""))
  
  for (bmk in cytok) { 
    
    krusk <- kruskal(ABset[,bmk],  ABset$Disease, console=F)
    ktest <- krusk$groups
    beeswarm(ABset[,bmk] ~ Disease, data=ABset, pch=21, ylab=bmk,
             bg=( brewer.pal(5, "Set3")), method="center", log=T)
    bxplot(ABset[,bmk] ~ Disease, data=ABset, add = TRUE, col=rgb(0, 0, 0, alpha=.5))
    mtext(at=c(1.2:5.2), side=1, line=0.1,ktest$M[match(levels(ABset$Disease), gsub("\\s","", ktest$trt))])
    mtext(side=3, text=bquote(italic("Kruskal-Wallis p="* .(round(krusk$statistics$p.chisq,3)))~
                                "letters refer to multiple comparison ("*Tukey[alpha~0.05]*")"))
    if(bmk %in% BLQs$TEST.NAME) { 
      abline(h=BLQs[BLQs$TEST.NAME==bmk,"LLOQ"], col=2, lty=2)
      axis(4, at=BLQs[BLQs$TEST.NAME==bmk,"LLOQ"], label="LLOQ", las=2, lwd=0, hadj = .5, cex.axis=.5, col.axis=2)
    } 
  }
  
  dev.off()
  
  
  
  
  pdf(paste("pdf/Clinical_BYdisease.pdf",sep=""))
  
  for (bmk in others) { 
    
    krusk <- kruskal(ABset[,bmk],  ABset$Disease, console=F)
    ktest <- krusk$groups
    beeswarm(ABset[,bmk] ~ Disease, data=ABset, pch=21, ylab=bmk,
             bg=( brewer.pal(5, "Set3")), method="center", log=T)
    bxplot(ABset[,bmk] ~ Disease, data=ABset, add = TRUE, col=rgb(0, 0, 0, alpha=.5))
    mtext(at=c(1.2:5.2), side=1, line=0.1,ktest$M[match(levels(ABset$Disease), gsub("\\s","", ktest$trt))])
    mtext(side=3, text=bquote(italic("Kruskal-Wallis p="* .(round(krusk$statistics$p.chisq,3)))~
                                "letters refer to multiple comparison ("*Tukey[alpha~0.05]*")"))
  } 
  
  dev.off()
  

 # Boxplots
  
  
  
  pdf(paste("pdf/LPAs_BYdisease_boxplot.pdf",sep=""))
  
  for (bmk in LPAs) { 
    
    conte <- aggregate(as.formula(paste(bmk, "~ Disease")), data=ABset, function(x) {sum(!is.na(x))}, na.action = NULL)[,2]
    
    levels(ABset$Disease_count) <- paste0(levels(ABset$Disease), " (n=", conte, ")")
    
    print(
      ggplot(ABset, aes_string(x="Disease_count", y=bmk)) + geom_boxplot() + 
      theme_bw() + xlab("Disease") + scale_y_continuous(trans = "log2")
    )
  } 
  
  dev.off()
  
  
  
  
  
  pdf(paste("pdf/LPCs_BYdisease_boxplot.pdf",sep=""))
  
  for (bmk in LPCs) { 
    
    conte <- aggregate(as.formula(paste(bmk, "~ Disease")), data=ABset, function(x) {sum(!is.na(x))}, na.action = NULL)[,2]
    
    levels(ABset$Disease_count) <- paste0(levels(ABset$Disease), " (n=", conte, ")")
    
    print(
      ggplot(ABset, aes_string(x="Disease_count", y=bmk)) + geom_boxplot() + 
        theme_bw() + xlab("Disease") + scale_y_continuous(trans = "log2")
    )
  } 
  
  dev.off()
  
  
  pdf(paste("pdf/ATXs_BYdisease_boxplot.pdf",sep=""))
  
  for (bmk in ATXs) { 
    
    conte <- aggregate(as.formula(paste(bmk, "~ Disease")), data=ABset, function(x) {sum(!is.na(x))}, na.action = NULL)[,2]
    
    levels(ABset$Disease_count) <- paste0(levels(ABset$Disease), " (n=", conte, ")")
    
    print(
      ggplot(ABset, aes_string(x="Disease_count", y=bmk)) + geom_boxplot() + 
        theme_bw() + xlab("Disease") + scale_y_continuous(trans = "log2")
    )
  } 
  
  dev.off()
  
  
  
  pdf(paste("pdf/Cytokines_BYdisease_boxplot.pdf",sep=""))
  
  for (bmk in cytok) { 
    
    conte <- aggregate(as.formula(paste(bmk, "~ Disease")), data=ABset, function(x) {sum(!is.na(x))}, na.action = NULL)[,2]
    
    levels(ABset$Disease_count) <- paste0(levels(ABset$Disease), " (n=", conte, ")")
    
  
      
    if(bmk %in% BLQs$TEST.NAME) { 
      print(
        ggplot(ABset, aes_string(x="Disease_count", y=bmk)) + geom_boxplot() + 
          theme_bw() + xlab("Disease") + scale_y_continuous(trans = "log2") +
          geom_hline(yintercept=BLQs[BLQs$TEST.NAME==bmk,"LLOQ"], linetype=2)
      )
    } else {
      print(
        ggplot(ABset, aes_string(x="Disease_count", y=bmk)) + geom_boxplot() + 
          theme_bw() + xlab("Disease") + scale_y_continuous(trans = "log2") 

      )
    } 
  }
  
  dev.off()
  
  
  
  pdf(paste("pdf/Cytokines_BYdisease_boxplot_points.pdf",sep=""))
  
  for (bmk in cytok) { 
    
    conte <- aggregate(as.formula(paste(bmk, "~ Disease")), data=ABset, function(x) {sum(!is.na(x))}, na.action = NULL)[,2]
    
    levels(ABset$Disease_count) <- paste0(levels(ABset$Disease), " (n=", conte, ")")
    
    
    
    if(bmk %in% BLQs$TEST.NAME) { 
      print(
        ggplot(ABset, aes_string(x="Disease_count", y=bmk)) + geom_boxplot(outlier.size = 0, alpha=0.2) +
          theme_bw() + theme(legend.position = "bottom", legend.direction = "horizontal" ) + 
          xlab("Disease") + scale_y_continuous(trans = "log2") +
          geom_point(aes(fill=Disease), shape=21, position=position_jitterdodge(), na.rm=T, size=2)+
          geom_hline(yintercept=BLQs[BLQs$TEST.NAME==bmk,"LLOQ"], linetype=2)
      )
    } else {
      print(
        ggplot(ABset, aes_string(x="Disease_count", y=bmk)) + geom_boxplot(outlier.size = 0, alpha=0.2) +
          theme_bw() + theme(legend.position = "bottom", legend.direction = "horizontal" ) + 
          xlab("Disease") + scale_y_continuous(trans = "log2") +
          geom_point(aes(fill=Disease), shape=21, position=position_jitterdodge(), na.rm=T, size=2)
          
      )
    } 
  }
  
  dev.off()
  
  
  
  pdf(paste("pdf/Clinical_BYdisease_boxplot.pdf",sep=""))
  
  for (bmk in others) { 
    
    conte <- aggregate(as.formula(paste(bmk, "~ Disease")), data=ABset, function(x) {sum(!is.na(x))}, na.action = NULL)[,2]
    
    levels(ABset$Disease_count) <- paste0(levels(ABset$Disease), " (n=", conte, ")")
    
    print(
      ggplot(ABset, aes_string(x="Disease_count", y=bmk)) + geom_boxplot() + 
        theme_bw() + xlab("Disease") + scale_y_continuous(trans = "log2")
    )
  } 
  
  dev.off()
  
  

###

rm(list = ls())

