# Exploratory annual-count forecasting. Run from the project root:
# source('R/forecast_publications.R'); forecast_publications('.')
# Retrieval: 2 December 2026. Only complete publication years through 2025.
forecast_publications <- function(root='.',start_year=NULL,first_target=2002,
        output_tag='',figure_stem='Figure2_publication_forecasts') {
  annual <- read.csv(file.path(root,'results/tables/annual_production.csv'))
  partial <- subset(annual,Year==2026)
  annual <- subset(annual,Year<=2025)
  full_n <- sum(annual$Documents)
  if(!is.null(start_year)) annual <- subset(annual,Year>=start_year)
  stopifnot(identical(as.integer(annual$Year),min(annual$Year):2025),all(annual$Documents>=0))
  y <- annual$Documents; years <- annual$Year
  # NB is an additional full-series distributional sensitivity fit, outside
  # the fixed six-method rolling-origin comparison.
  models <- c('Naive','Five-year mean','Quadratic OLS','Quadratic Poisson',
              'Bagged trees','Neural network')
  ml <- c('Bagged trees','Neural network')
  # All tuning values are fixed before chronological evaluation.
  features <- function(z, year) c(time=(year-2000)/10,
        lag1=tail(z,1),lag2=tail(z,2)[1],lag3=tail(z,3)[1],mean5=mean(tail(z,5)))
  fit_model <- function(z, yr, model) {
    if(model=='Naive') return(list(model=model,z=z,yr=yr))
    if(model=='Five-year mean') return(list(model=model,z=z,yr=yr))
    if(grepl('Quadratic',model)) {
      d <- data.frame(y=z,t=(yr-2000)/10)
      fit <- switch(model,
        'Quadratic OLS'=lm(y~t+I(t^2),data=d),
        'Quadratic Poisson'=glm(y~t+I(t^2),data=d,family=poisson()),
        'Quadratic negative binomial'=suppressWarnings(MASS::glm.nb(y~t+I(t^2),data=d,control=glm.control(maxit=100))))
      return(list(model=model,z=z,yr=yr,fit=fit))
    }
    ix <- 6:length(z)
    x <- t(vapply(ix,function(i) features(z[seq_len(i-1)],yr[i]),numeric(5)))
    d <- data.frame(y=z[ix],x)
    set.seed(20261202+length(z))
    if(model=='Bagged trees') {
      fits <- lapply(1:100,function(b) rpart::rpart(y~.,data=d[sample(nrow(d),replace=TRUE),],
            method='anova',control=rpart::rpart.control(cp=0,minsplit=8,minbucket=4,maxdepth=3,xval=0)))
      return(list(model=model,z=z,yr=yr,fits=fits))
    }
    mu <- colMeans(x); sc <- apply(x,2,sd); sc[sc==0] <- 1
    xs <- sweep(sweep(x,2,mu),2,sc); ys <- max(sd(z[ix]),1)
    fits <- lapply(1:5,function(b) nnet::nnet(xs,z[ix]/ys,size=2,decay=1,
                  linout=TRUE,maxit=2000,trace=FALSE))
    list(model=model,z=z,yr=yr,fits=fits,mu=mu,sc=sc,ys=ys)
  }
  predict_model <- function(obj,h=1) {
    z <- obj$z; yr <- max(obj$yr); ans <- numeric(h)
    for(k in seq_len(h)) {
      nextyear <- yr+k
      p <- if(obj$model=='Naive') tail(z,1) else if(obj$model=='Five-year mean') mean(tail(z,5)) else
        if(grepl('Quadratic',obj$model)) as.numeric(predict(obj$fit,newdata=data.frame(t=(nextyear-2000)/10),
                        type=if(obj$model=='Quadratic OLS') 'response' else 'response')) else {
          x <- matrix(features(z,nextyear),nrow=1,dimnames=list(NULL,c('time','lag1','lag2','lag3','mean5')))
          if(obj$model=='Bagged trees') mean(vapply(obj$fits,function(f) as.numeric(predict(f,as.data.frame(x))),numeric(1))) else {
            x <- sweep(sweep(x,2,obj$mu),2,obj$sc)
            mean(vapply(obj$fits,function(f) as.numeric(predict(f,x))*obj$ys,numeric(1)))
          }
        }
      if(!is.finite(p)) stop('Non-finite forecast: ',obj$model)
      ans[k] <- max(0,p); z <- c(z,ans[k])
    }
    ans
  }
  # The first origin is the year preceding first_target. Training length is
  # determined by the actual earliest publication year; restricted history has twelve.
  evaluations <- list(); j <- 0L
  initial <- match(first_target,years)-1L
  stopifnot(is.finite(initial),initial>=12)
  for(origin in initial:(length(y)-1)) for(m in models) {
    obj <- fit_model(y[1:origin],years[1:origin],m)
    ph <- predict_model(obj,min(2,length(y)-origin))
    for(h in seq_along(ph)) {
      j <- j+1L; target <- origin+h
      evaluations[[j]] <- data.frame(Model=m,Origin=years[origin],Year=years[target],
          Horizon=h,Observed=y[target],Predicted=ph[h],Error=y[target]-ph[h],
          Phase=if(years[target]<=2017) 'Development' else 'Test')
    }
  }
  ev <- do.call(rbind,evaluations)
  scores <- do.call(rbind,lapply(models,function(m) {
    d <- subset(ev,Model==m & Horizon==1 & Phase=='Development')
    te <- subset(ev,Model==m & Horizon==1 & Phase=='Test')
    data.frame(Model=m,Family=if(m %in% ml) 'Machine learning' else 'Benchmark/statistical',
      Development_n=nrow(d),Development_RMSE=sqrt(mean(d$Error^2)),Development_MAE=mean(abs(d$Error)),
      Test_n=nrow(te),Test_RMSE=sqrt(mean(te$Error^2)),Test_MAE=mean(abs(te$Error)))
  }))
  scores <- scores[order(scores$Development_RMSE,scores$Development_MAE),]
  selected <- scores$Model[1]; bestml <- scores$Model[which(scores$Model %in% ml)[1]]
  scores$Selected <- scores$Model==selected
  finals <- list(); j <- 0
  for(m in models) {
    obj <- fit_model(y,years,m); ph <- predict_model(obj,2)
    for(h in 1:2) {
      # Historical out-of-sample errors; no formal coverage guarantee in this small series.
      errors <- subset(ev,Model==m & Horizon==h)$Error
      q <- as.numeric(quantile(errors,c(.025,.975),type=8))
      j <- j+1; finals[[j]] <- data.frame(Model=m,Year=2025+h,Horizon=h,Point=ph[h],
          Lower95=max(0,floor(ph[h]+q[1])),Upper95=max(0,ceiling(ph[h]+q[2])),Calibration_n=length(errors),
          Selected=m==selected,Best_ML=m==bestml,Retrieval_date='2026-12-02')
    }
  }
  fc <- do.call(rbind,finals)
  ols <- fit_model(y,years,'Quadratic OLS')$fit
  po <- fit_model(y,years,'Quadratic Poisson')$fit
  nb <- fit_model(y,years,'Quadratic negative binomial')$fit
  diag <- data.frame(Metric=c('OLS_R_squared','OLS_residual_RMSE','OLS_AIC','OLS_BIC',
      'OLS_intercept','OLS_centered_decade_linear','OLS_centered_decade_quadratic',
      'Poisson_Pearson_dispersion','NB_theta'),
      Value=c(summary(ols)$r.squared,sqrt(mean(residuals(ols)^2)),AIC(ols),BIC(ols),coef(ols),
          sum(residuals(po,type='pearson')^2)/df.residual(po),nb$theta))
  outdir <- file.path(root,'results/forecasts',output_tag)
  dir.create(outdir,recursive=TRUE,showWarnings=FALSE)
  wr <- function(d,n) write.csv(d,file.path(outdir,n),row.names=FALSE,fileEncoding='UTF-8')
  wr(ev,'rolling_origin_predictions.csv'); wr(scores,'model_comparison.csv')
  wr(fc,'forecasts_2026_2027.csv'); wr(diag,'quadratic_diagnostics.csv')
  olspi <- predict(ols,newdata=data.frame(t=((2026:2027)-2000)/10),interval='prediction')
  wr(data.frame(Year=2026:2027,OLS_point=olspi[,1],OLS_lower95=olspi[,2],OLS_upper95=olspi[,3],
      NB_point=as.numeric(predict(nb,newdata=data.frame(t=((2026:2027)-2000)/10),type='response'))),
      'quadratic_sensitivity.csv')
  # Meaningful checks of chronology, benchmarks, and repeated fitting.
  stopifnot(all(ev$Origin<ev$Year),all(ev$Year-ev$Origin==ev$Horizon),
    all(scores$Development_n==2017-first_target+1),all(scores$Test_n==8),all(fc$Point>=0),
    all(fc$Lower95<=fc$Upper95),all(is.finite(fc$Point)))
  nv <- subset(ev,Model=='Naive' & Horizon==1)
  stopifnot(all(nv$Predicted==y[match(nv$Origin,years)]))
  mlcheck <- predict_model(fit_model(y,years,bestml),2)
  stopifnot(isTRUE(all.equal(mlcheck,subset(fc,Model==bestml)$Point)))
  # Compare every prefix forecast with a second run; future values are never passed.
  check <- subset(ev,Origin==2017 & Horizon==1 & Model==bestml)
  keep <- years<=2017
  stopifnot(isTRUE(all.equal(check$Predicted,predict_model(fit_model(y[keep],years[keep],bestml),1))))
  writeLines(c(sprintf('PASS: %d complete calendar years and %d documents (%d in full corpus).',length(y),sum(y),full_n),
    sprintf('PASS: chronological origins, %d development and 8 held-out one-step targets per model.',2017-first_target+1),
    'PASS: naive benchmark equals the last observed value.',
    'PASS: deterministic repeated ML fits; prefix-only features and scaling.',
    'PASS: finite nonnegative forecasts and ordered uncertainty limits.'),
    file.path(outdir,'validation.txt'))
  plot_forecast <- function() {
    par(mfrow=c(2,1),mar=c(4.1,4.6,2.2,1),mgp=c(2.7,.8,0),las=1,cex=.88)
    sel <- subset(fc,Model==selected); nn <- subset(fc,Model==bestml)
    ymax <- max(y,sel$Upper95,nn$Upper95,predict(ols))*1.08
    plot(years,y,type='o',pch=16,cex=.55,col='#206399',lwd=1,xlim=c(min(years),2029),ylim=c(0,ymax),
         xlab='Publication year',ylab='Publications',main='A  Annual output and exploratory forecasts',bty='l',xaxt='n')
    axis(1,at=c(seq(ceiling(min(years)/5)*5,2015,5),2020,2027))
    lines(years,pmax(0,predict(ols)),col='#B84935',lwd=1.2)
    abline(v=2025.5,lty=3,col='grey50')
    if(nrow(partial)) points(partial$Year,partial$Documents,pch=1,cex=1,col='#C56B22')
    arrows(sel$Year-.12,sel$Lower95,sel$Year-.12,sel$Upper95,angle=90,code=3,length=.04,col='#22784D',lwd=1.3)
    points(sel$Year-.12,sel$Point,pch=17,col='#22784D',cex=1)
    if(bestml!=selected) {
      arrows(nn$Year+.12,nn$Lower95,nn$Year+.12,nn$Upper95,angle=90,code=3,length=.04,col='#8254A4',lwd=1.1)
      points(nn$Year+.12,nn$Point,pch=15,col='#8254A4',cex=.8)
    }
    legend('topleft',legend=c(sprintf('Observed (%d-2025)',min(years)),'Quadratic OLS fit',paste('Selected:',selected),
          if(bestml!=selected) paste('Best ML:',bestml),'2026 partial snapshot'),
          col=c('#206399','#B84935','#22784D',if(bestml!=selected) '#8254A4','#C56B22'),
          pch=c(16,NA,17,if(bestml!=selected) 15,1),lty=c(1,1,NA,if(bestml!=selected) NA,NA),
          bty='n',cex=.75)
    ss <- scores[order(scores$Test_RMSE,decreasing=TRUE),]
    par(mar=c(4.1,12,2.2,1))
    bp <- barplot(ss$Test_RMSE,names.arg=ss$Model,horiz=TRUE,col=ifelse(ss$Selected,'#22784D',
              ifelse(ss$Family=='Machine learning','#8254A4','#A7B5C0')),border=NA,
              xlab='One-step RMSE (publications)',main='B  Chronological test performance (2018-2025)',
              xlim=c(0,max(ss$Test_RMSE)*1.18),cex.names=.9)
    text(ss$Test_RMSE,bp,labels=sprintf(' %.2f',ss$Test_RMSE),pos=4,cex=.8)
  }
  fig <- file.path(root,'results/figures',figure_stem)
  pdf(paste0(fig,'.pdf'),width=6.3,height=5.8,useDingbats=FALSE,family='Times',pointsize=11); plot_forecast(); dev.off()
  png(paste0(fig,'.png'),width=6.3,height=5.8,units='in',res=600,type='cairo',family='Times New Roman',pointsize=11); plot_forecast(); dev.off()
  caption <- paste(if(nzchar(output_tag)) 'Supplementary forecast figure.' else 'Figure 2.', 'Annual publication output and exploratory prediction.',
    '(A) Observed counts in the search-defined corpus, descriptive quadratic OLS fit, and forecasts for 2026 and 2027.',
    'The model selected by development-period RMSE and the best machine learning model are indicated.',
    'Bars show approximate nominal 95% intervals from horizon-specific historical out-of-sample errors; coverage is not guaranteed.',
    sprintf('(B) One-step rolling-origin RMSE in the 2018-2025 chronological test period. Selection used %d-2017 development targets only. Training series: %d-2025.',first_target,min(years)),
    'Data retrieved on 2 December 2026; partial 2026 is included in descriptive bibliometrics and displayed separately, but excluded from model training because the year was incomplete.',
    'Forecasts describe the search-defined corpus and do not predict clinical thromboembolic risk.')
  writeLines(caption,paste0(fig,'_caption.txt'))
  capture.output(sessionInfo(),file=file.path(outdir,'sessionInfo.txt'))
  print(scores); print(subset(fc,Selected | Best_ML)); print(diag)
  invisible(list(scores=scores,forecasts=fc,selected=selected,bestml=bestml))
}
