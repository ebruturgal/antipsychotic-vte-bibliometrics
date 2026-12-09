summarize_robustness <- function(root='.') {
  folder<-file.path(root,'results/forecasts')
  read<-function(tag,name) read.csv(file.path(folder,tag,name),check.names=FALSE)
  a<-read('','model_comparison.csv');b<-read('restricted_2000','model_comparison.csv');c<-read('matched_full','model_comparison.csv')
  f<-read('','forecasts_2026_2027.csv');g<-read('restricted_2000','forecasts_2026_2027.csv')
  z<-merge(a,b,by='Model',suffixes=c('_full','_since2000'))
  z<-merge(z,c[,c('Model','Development_RMSE','Development_MAE')],by='Model')
  names(z)[names(z)=='Development_RMSE']<-'Development_RMSE_full_matched'
  names(z)[names(z)=='Development_MAE']<-'Development_MAE_full_matched'
  z$Test_RMSE_change_since2000_minus_full<-z$Test_RMSE_since2000-z$Test_RMSE_full
  write.csv(z,file.path(folder,'Supplementary_Table_S3_period_comparison.csv'),row.names=FALSE)
  start<-min(read.csv(file.path(root,'results/tables/annual_production.csv'))$Year)
  full_period<-paste0(start,'-2025')
  f$Period<-full_period;g$Period<-'2000-2025'
  both<-rbind(f,g)
  write.csv(both,file.path(folder,'forecast_period_comparison.csv'),row.names=FALSE)
  # Invariant local benchmarks are a design property, not independent evidence of robustness.
  for(m in c('Naive','Five-year mean')) {
    aa<-subset(a,Model==m)$Test_RMSE;bb<-subset(b,Model==m)$Test_RMSE
    stopifnot(isTRUE(all.equal(aa,bb)),isTRUE(all.equal(subset(f,Model==m)$Point,subset(g,Model==m)$Point)))
  }
  ev1<-read('','rolling_origin_predictions.csv');ev2<-read('restricted_2000','rolling_origin_predictions.csv')
  stopifnot(identical(sort(unique(subset(ev1,Phase=='Test' & Horizon==1)$Year)),2018:2025),
    identical(sort(unique(subset(ev2,Phase=='Test' & Horizon==1)$Year)),2018:2025))
  cols <- c('#206399','#CD7945')
  draw <- function(){
 layout(matrix(1:6,ncol=1),heights=c(.35,.4,2.85,.4,.85,2.8))
 par(family='serif',cex=1,las=1)
 header <- function(txt){par(mar=c(0,0,0,0));plot.new();text(.5,.5,txt,font=2,cex=1.13)}
 header('A  Same chronological test years (2018-2025)')
 par(mar=c(0,0,0,0));plot.new()
 legend('center',legend=c('From 1964','From 2000'),fill=cols,border=NA,bty='n',horiz=TRUE,cex=.96)
 par(mar=c(4.0,10.2,.2,1.4),mgp=c(2.6,.8,0))
 ord <- order(a$Test_RMSE,decreasing=TRUE);aa<-a[ord,];bb<-b[match(aa$Model,b$Model),]
 mat <- rbind(aa$Test_RMSE,bb$Test_RMSE)
 barplot(mat,beside=TRUE,horiz=TRUE,names.arg=aa$Model,col=cols,border=NA,
         xlim=c(0,26),xlab='One-step RMSE (publications)',cex.names=1,space=c(.10,.7))
 header('B  Development-selected forecasts and best ML')
 par(mar=c(0,0,0,0));plot.new()
 legend('center',legend=c('Selected (from 1964): Naive','Selected (from 2000): Five-year mean',
       'Best ML: history from 1964','Best ML: history from 2000'),
       col=c('#22784D','#5C913B',cols),pch=c(17,2,16,15),lty=c(1,2,1,1),
       bty='n',cex=.95,ncol=1,y.intersp=1.05)
 par(mar=c(4.1,5.2,.3,1.4),mgp=c(2.8,.8,0))
 s1<-subset(f,Selected);s2<-subset(g,Selected)
 m1<-subset(f,Best_ML);m2<-subset(g,Best_ML)
 stopifnot(unique(s1$Model)=='Naive',unique(s2$Model)=='Five-year mean')
 x<-2026:2027
 plot(x,s1$Point,type='b',pch=17,col='#22784D',lwd=1.4,
      ylim=c(0,max(m1$Upper95,m2$Upper95,s1$Upper95,s2$Upper95)*1.08),
      xlim=c(2025.65,2027.35),xaxt='n',xlab='Forecast publication year',
      ylab='Predicted publications',bty='l')
 axis(1,at=x)
 lines(x,s2$Point,type='b',pch=2,col='#5C913B',lwd=1.4,lty=2)
 for(i in 1:2){z<-list(m1,m2)[[i]];xx<-x+c(-.10,.10)[i]
  arrows(xx,z$Lower95,xx,z$Upper95,angle=90,code=3,length=.06,col=cols[i],lwd=1.1)
  lines(xx,z$Point,type='b',pch=c(16,15)[i],col=cols[i],lwd=1.4)
 }
}
  stem<-file.path(root,'results/figures/FigureS3_period_robustness')
  pdf(paste0(stem,'.pdf'),width=8.5,height=9.3,useDingbats=FALSE,family='Times',pointsize=11);draw();dev.off()
  png(paste0(stem,'.png'),width=8.5,height=9.3,units='in',res=600,type='cairo',family='Times New Roman',pointsize=11);draw();dev.off()
  writeLines(c('PASS: identical 2018-2025 test targets in both period analyses.',
    'PASS: naive and trailing-five-year forecasts are invariant to exclusion of pre-2000 history, by construction.',
    'Primary full-series selection uses 2002-2017 development targets; period-restricted selection uses 2012-2017.',
    'An additional full-history analysis uses matched 2012-2017 development targets to separate selection-window effects.',
    'Only six matched development targets and eight test targets are available; model comparisons remain exploratory.'),
    file.path(folder,'period_comparison_validation.txt'))
}
