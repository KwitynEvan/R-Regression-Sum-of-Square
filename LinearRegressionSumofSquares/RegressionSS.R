library(scales)
TSA <-read.csv("tsa - Copy.csv")

specify_decimal <- function(x,k){trimws(format(round(x,k),nsmall=k, big.mark=","))}
reg.conf.intervals <- function(x, y) {
  n <- length(x) # Find length of y to use as sample size
  lm.model <- lm(y ~ x) # Fit linear model
  
  # Extract fitted coefficients from model object
  b0 <- lm.model$coefficients[1]
  b1 <- lm.model$coefficients[2]
  
  t.val <- qt(0.975, n - 2) # Calculate critical t-value
  
  # Fit linear model with extracted coefficients
  x_new <- 1:max(x)
  y.fit <- b1 * x_new + b0
  
  # Find the standard error of the regression line
  se <- sqrt(sum((y.fit)^2) / (n - 2)) * sqrt(1 / n + (x - mean(x))^2 / sum((x - mean(x))^2))
  
  #se <- sqrt(sd1*sd1/num1+sd2*sd2/num2)
  error <- qt(0.975,df=length(x)-1)*sd(y)/sqrt(length(x)) 
  
  # Fit a new linear model that extends past the given data points (for plotting)
  x_new2 <- 1:max(x + 100)
  y.fit2 <- b1 * x_new2 + b0
  
  # Warnings of mismatched lengths are suppressed
  slope.upper <- suppressWarnings(y.fit2 + t.val * error)
  slope.lower <- suppressWarnings(y.fit2 - t.val * error)
  
  # Collect the computed confidence bands into a data.frame and name the colums
  bands <- data.frame(cbind(slope.lower, slope.upper))
  colnames(bands) <- c('Lower Confidence Band', 'Upper Confidence Band')
  
  # Plot the computed confidence bands
  lines(bands[1], col = 'grey35', lty = 2, lwd = 3)
  lines(bands[2], col = 'grey35', lty = 2, lwd = 3)
  
  #return(bands)
} #function output for 95% Confidence Interval. EK Standard Error IS calculated correctly!! :)

colnames(TSA)=c("OrgName","Year","ppl","YearNum","Date")
PWS.plotset<-TSA

PWS.plotset$Date <- as.Date(PWS.plotset$Date, format="%m/%d/%Y")

PWS.plotset<-PWS.plotset[!(PWS.plotset$Date>=as.Date("2020-03-01", format="%Y-%m-%d") &
                           PWS.plotset$Date<=as.Date("2023-01-01", format="%Y-%m-%d")), ]


PWS.plotset$RowNumber <-seq_len(nrow(PWS.plotset))


windows()
plot.new()

ymax<-max(PWS.plotset$ppl+100)

lin.plot<-lm(ppl ~ RowNumber, data=PWS.plotset) ##Linear Regression Model
lin.plot2<-predict(lin.plot)
lin.plot_summary<-summary(lin.plot)
r_squared<-lin.plot_summary$r.squared
print(r_squared)

a0 <- lin.plot$coefficients[1]  # Extract fitted coefficients from model object
a1 <- lin.plot$coefficients[2]  # Extract fitted coefficients from model object

logEstimate = lm(ppl ~ log(RowNumber), data=PWS.plotset) ##Logarithmic Regression Model
logEstimate2 = predict(logEstimate)

b0 <- logEstimate$coefficients[1] #outputs for logarithmic equation text
b1 <- logEstimate$coefficients[2] #outputs for logarithmic equation text

exponential.model <- lm(log(ppl)~ RowNumber, data=PWS.plotset) ##Exponential Regression Model
Counts.exponential2 <- exp(predict(exponential.model))

c0 <- exponential.model$coefficients[1] #outputs for exponential equation text
c1 <- exponential.model$coefficients[2] #outputs for exponential equation text

dates<-seq(as.Date("2025-08-01"), as.Date("2025-09-03"), by= "day")
#create a dataframe with the dates
pred.2060<-data.frame(Date=dates)

top<-max(PWS.plotset$RowNumber)+33
pred.2060$RowNumber<-c(max(PWS.plotset$RowNumber):top)

names(pred.2060)[1] <- "Year"
pred.2060$lin<-predict(lin.plot, newdata = pred.2060)
pred.2060$log<-predict(logEstimate, newdata=pred.2060)
pred.2060$exp<-exp(predict(exponential.model, newdata = pred.2060))

cooksd <- cooks.distance(lin.plot)   

ylimupper<-ifelse(pred.2060$exp[2438]<ymax,pred.2060$exp[2438]>ymax,ymax)

plot(ppl ~ RowNumber, data=PWS.plotset,ylab="TSA (Number of Passengers per Day)",
     xlab="Date (Year)",col.lab="black",mgp=c(2.5,1,0), cex = 1.80, pch=21, col=ifelse(cooksd>7.5*mean(cooksd, na.rm=T),"red","black"),
     bg='#708090', cex.main=0.5,yaxt="n", xaxt="n") #xaxt="n" needed to clear out xlim. Creating custom axis on line below
     axis(1, at = PWS.plotset$RowNumber,labels=format(PWS.plotset$Date, "%b-%Y"),las=1,tick=FALSE, cex.axis=0.8,mgp=c(3,0.25,0))#stipulates new xaxis. 1=x-axis
     axis(2, at = pretty(PWS.plotset$ppl),labels=format(pretty(PWS.plotset$ppl), big.mark=","),las=3,cex.axis=0.8)#stipulates new xaxis. 2=x-axis
     
reg.conf.intervals(PWS.plotset$RowNumber, PWS.plotset$ppl) #output from 95% Confindence Interval function 

lines(PWS.plotset$RowNumber, predict(lin.plot), col='#CE0000', lwd=2.5)
lines(PWS.plotset$RowNumber, logEstimate2, col='#FF9E00', lwd=2.5) #object$colname = object[["colname]]
lines(PWS.plotset$RowNumber, Counts.exponential2,lwd=2.5, col = "#009ECE") #object$colname = object[["colname]

points(x=pred.2060$RowNumber, y=pred.2060$lin, col = '#CE0000', lwd = 2.3)
points(x=pred.2060$RowNumber, y=pred.2060$log, col = '#FF9E00', lwd = 2.3)
points(x=pred.2060$RowNumber, y=pred.2060$exp, col = '#009ECE', lwd = 2.3)

legend("bottomleft", legend=c("Linear", "Logarithmic","Exponential","Linear 95% CI","TSA Passengers per Day"),
       col=c("#CE0000", "#FF9E00","#009ECE","grey35","#708090"), lty=c(1,1,1,2,NA), pch=c(NA,NA,NA,NA,19), cex=0.7,box.lty=0,inset=c(-0.12,-0.2), xpd=TRUE, bty="n")



title(paste0("TSA Number of Labor Day Passengers Predictive Model"), line=3.2, cex.main=1.2)
#title(paste0("SUBHEADER"), line=3.1, cex.main=1.2)
#title(paste0("TITLE"), line=2.1, cex.main=1.2)

title(paste0("Adj R^2 (Lin) = ",specify_decimal(summary(lin.plot)$adj.r.squared,3)),line=1.35, cex.main=0.6, adj=0.02)
title(paste0("y = ", specify_decimal(a1,2), "*x ", specify_decimal(a0,1)), line=0.80, cex.main=0.6, adj=0.02)
#title(paste0("p-value = ", specify_decimal(summary(lin.plot)$coefficients[2,4],3)),line=0.2, cex.main=0.6, adj=0.02)
title(paste0("p-value", ifelse(summary(lin.plot)$coefficients[2,4]<0.05," < 0.05"," = "), specify_decimal(summary(lin.plot)$coefficients[2,4],3)),line=0.2, cex.main=0.6, adj=0.02)


title(paste0("Adj R^2 (Log) = ",specify_decimal(summary(logEstimate)$adj.r.squared,3)),line=1.35, cex.main=0.6, adj=0.35)
title(paste0("y = ", specify_decimal(b1,2), "*x ", specify_decimal(b0,1)), line=0.80, cex.main=0.595, adj=0.35)
title(paste0("p-value = ", specify_decimal(summary(logEstimate)$coefficients[2,4],3)),line=0.2, cex.main=0.6, adj=0.35)

title(paste0("Adj R^2 (Exp) = ",specify_decimal(summary(exponential.model)$adj.r.squared,3)),line=1.35, cex.main=0.6, adj=0.68)
title(paste0("y = ", specify_decimal(c1,2), "*x ", specify_decimal(c0,1)), line=0.80, cex.main=0.6, adj=0.68)
title(paste0("p-value = ", specify_decimal(summary(exponential.model)$coefficients[2,4],3)),line=0.2, cex.main=0.6, adj=0.68)

title(paste0("Pred Lin(PPL(y)) = ",specify_decimal(pred.2060$lin[29]+pred.2060$lin[30]+pred.2060$lin[31]+pred.2060$lin[32],0)),line=1.35, cex.main=0.6, adj=.98)
title(paste0("Pred Log(PPL(y)) = ",specify_decimal(pred.2060$log[29]+pred.2060$log[30]+pred.2060$log[31]+pred.2060$log[32],0)),line=0.80, cex.main=0.6, adj=.98)
title(paste0("Pred Exp(PPL(y)) = ",specify_decimal(pred.2060$exp[29]+pred.2060$exp[30]+pred.2060$exp[31]+pred.2060$exp[32],0)),line=0.2, cex.main=0.6, adj=.98)
lines(x=pred.2060$Year, y=pred.2060$lin.lwr, col = '#708090', lty = 2, lwd = 2.0)
