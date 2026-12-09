d <- read.csv('data/processed/world_map_polygons.csv')
dest <- 'results/figures/'
draw <- function(){
 par(mar=c(0,0,0,0),family='serif',xaxs='i',yaxs='i')
 plot.new();plot.window(xlim=c(-181,181),ylim=c(-100,115),asp=1)
 pal <- c('#e8e8e8','#deebf7','#c6dbef','#9ecae1','#6baed6','#4292c6','#2171b5','#084594')
 for(z in split(d,d$polygon)){
  k <- if(z$n[1]==0)1 else findInterval(z$n[1],c(1,2,6,11,26,51,101))+1
  polygon(z$lon,z$lat,col=pal[k],border='#ffffff',lwd=.3)
 }
 text(-179,110,'Publication output by country',adj=c(0,1),font=2,cex=1.35)
 text(-179,98,'1964-2026 (through 2 December 2026)',adj=c(0,1),cex=.98)
 legend('bottomleft',inset=c(.012,.085),title='Publications (full counts)',
        legend=c('No assigned publications','1','2-5','6-10','11-25','26-50','51-100','101-425'),
        fill=pal,border=NA,bty='n',ncol=4,cex=.84,x.intersp=.6,y.intersp=1.15)
 text(-179,-89,'57 publications lacked country information; the historical Czechoslovakia label (n = 2) is not mapped.',adj=0,cex=.71)
 text(-179,-97,'Multiple countries may contribute to one publication. Boundaries: Natural Earth (1:50m).',adj=0,cex=.71)
}
png(paste0(dest,'Main_Figure3B_world_map.png'),width=4200,height=2520,res=400,type='cairo');draw();dev.off()
pdf(paste0(dest,'Main_Figure3B_world_map.pdf'),width=10.5,height=6.3,useDingbats=FALSE);draw();dev.off()
