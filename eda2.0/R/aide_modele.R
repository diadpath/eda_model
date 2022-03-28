test_distribution=function(modele,graphique=1:2,page=0,...)
{
  essai=data.frame(fit=modele$fitted.value,erreur=modele$y-modele$fitted.value,y=modele$y,res=residuals(modele))
  essai$cut=cut(essai$fit,quantile(essai$fit,prob=seq(0,1, length.out=round(dim(essai)[1]/50))))
  
  essai$lfit=switch(modele$family$family,gaussian=essai$fit,Gamma=2*log(essai$fit),poisson=2*sqrt(essai$fit),binomial=2*asin(essai$fit),inverse.gaussian=-2/sqrt(essai$fit))

  if(page==1) layout(matrix(1:length(graphique),nrow=1))
  
  if(1 %in% graphique)
  {
    #graph §12.6.1 dans McCullagh et Nelder 1989
    plot(essai$lfit,essai$res,pch='.',cex=2,xlab="transformed fitted value",ylab="standardized deviance residuals",...)
    sm=smooth.spline(essai[!is.na(essai$res),"lfit"],essai[!is.na(essai$res),"res"],df=4)
    points(sm,type="l",col="red")
  #  abline(h=0,col="gray")
  #  abline(h=mean(essai$res,na.rm=T),col="black")
    require(quantreg)
    quantile.05=rq(res~poly(lfit,degree=4),data=essai,tau=0.05)
    predit.05=data.frame(lfit=quantile(essai$lfit,prob=seq(0,1,.01)),p=NA)
    predit.05$p=predict(quantile.05,newdata=predit.05)
    quantile.95=rq(res~poly(lfit,degree=4),data=essai,tau=0.95)
    predit.95=data.frame(lfit=quantile(essai$lfit,prob=seq(0,1,.01)),p=NA)
    predit.95$p=predict(quantile.95,newdata=predit.95)
    
    lines(predit.05,col="green")
    lines(predit.95,col="green")
  
  #  legend("bottomleft",legend=)  
  #  mean(essai$res,na.rm=TRUE)
  #  median(essai$res,na.rm=TRUE)
  }
  if(2 %in% graphique)
  {
  #graph log(mean), log(var)  
    m=tapply(essai$y,essai$cut,mean)
    v=tapply(essai$y,essai$cut,var)
    plot(log(m),log(v),xlab="log(mean)",ylab="log(variance)",...)
    reg=lm(log(v)~log(m))
    abline(reg,col="red")
    text(x=log(min(m)*1.1),y=log(max(v)*0.9),labels=paste("log(variance) = ",round(coef(reg)[2],1)," x log(mean) ",switch(as.character(sign(coef(reg)[1])),"-1"="-","1"="+")," ",round(abs(coef(reg)[1]),1),sep=""),pos=4)
    return(reg)
  }
}