# Publication selection, annual output, and Bradford/Lotka figures in base R.
plot_core_indicators <- function(root='.',M,YY,JT,LK) {
  N<-nrow(M);boundaries<-vapply(c(1,2),function(z)which(JT$Cumulative_publications>=z*N/3)[1],0L)
  dir.create(file.path(root,'results/figures'),recursive=TRUE,showWarnings=FALSE)
  draw<-function(stem,fun,width=6.3,height=4.5) {
    pdf(file.path(root,'results/figures',paste0(stem,'.pdf')),width=width,height=height,family='Times',pointsize=11)
    fun();dev.off()
    png(file.path(root,'results/figures',paste0(stem,'.png')),width=width,height=height,units='in',res=600,type='cairo',family='Times New Roman',pointsize=11)
    fun();dev.off()
  }
  draw('Figure2_annual_production',function(){par(mar=c(4.3,4.4,1,1));plot(YY$Year,YY$Documents,type='h',lwd=1,col='#233B57',xlab='Publication year',ylab='Number of publications');points(YY$Year,YY$Documents,pch=16,cex=.45,col='#233B57')})
  draw('Figure4_Bradford_Lotka',function(){
    par(mfrow=c(1,2),mar=c(4.4,4.2,2,1))
    plot(JT$Rank,JT$Cumulative_publications,type='l',log='x',lwd=1,xlab='Journal rank (log scale)',ylab='Cumulative publications',main='A  Bradford dispersion');abline(v=boundaries,lty=2,col='gray50',lwd=.7)
    plot(LK$Publications,LK$Observed_fraction,log='xy',pch=16,cex=.6,xlab='Publications per author',ylab='Fraction of authors',main='B  Lotka productivity')
    lines(LK$Publications,LK$Fitted_regression_fraction,lwd=1,col='#233B57');lines(LK$Publications,LK$Theoretical_beta2_fraction,lty=2,lwd=.7,col='gray50')
    legend('topright',legend=c('Observed','Log-linear fit','Theoretical beta = 2'),pch=c(16,NA,NA),lty=c(NA,1,2),cex=.78,bty='n')
  },height=3.4)
  draw('Figure1_selection_flow',function(){
    par(mar=c(0,0,0,0));plot.new();plot.window(xlim=c(0,1),ylim=c(0,1))
    boxtext<-function(x,y,txt,w=.42,h=.11){rect(x-w/2,y-h/2,x+w/2,y+h/2,lwd=.75);text(x,y,txt,cex=.80)}
    boxtext(.25,.91,'Web of Science\n418 records');boxtext(.75,.91,'Scopus\n1,459 records')
    arrows(c(.25,.75),.85,c(.25,.75),.78,length=.06,lwd=.75)
    boxtext(.25,.71,'Snapshot through 2 Dec 2026; All languages\nArticle/Review; no book chapters\n321 records',h=.14)
    boxtext(.75,.71,'Snapshot through 2 Dec 2026; All languages\nArticle/Review\n1,233 records',h=.14)
    arrows(c(.25,.75),.64,c(.5,.5),.55,length=.06,lwd=.75)
    boxtext(.5,.48,'Combined filtered records\nn = 1,554',w=.55)
    arrows(.5,.425,.5,.34,length=.06,lwd=.75)
    text(.76,.38,'233 redundant\nrepresentations removed',cex=.78)
    boxtext(.5,.27,'Unique records after deduplication\nn = 1,321',w=.65)
    arrows(.5,.215,.5,.15,length=.06,lwd=.75)
    boxtext(.5,.08,paste0('Records included in bibliometric analyses: ',format(N,big.mark=','),
      '\nAdditional content exclusions: 0\nNo title/abstract/full-text eligibility screening'),w=.87,h=.14)
  },height=6.3)
}
