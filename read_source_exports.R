# Helpers for optional private-export preprocessing; raw exports are not distributed.
read_utf8 <- function(p) {z<-rawToChar(readBin(p,'raw',n=file.info(p)$size));Encoding(z)<-'UTF-8';sub('^\ufeff','',z)}
read_csv <- function(p) read.csv(text=read_utf8(p),check.names=FALSE,encoding='UTF-8',na.strings=NULL,colClasses='character')
write_csv <- function(x,p) write.csv(x,p,row.names=FALSE,na='',fileEncoding='UTF-8')
clean <- function(x) trimws(gsub('[[:space:]]+',' ',x))
ascii <- function(x) {
  x <- chartr('ıİşŞğĞüÜöÖçÇ','iIsSgGuUoOcC',x)
  z <- iconv(x, from='UTF-8', to='ASCII//TRANSLIT', sub='')
  z[is.na(z)] <- ''; tolower(z)
}
key <- function(x) gsub('[^a-z0-9]','',ascii(x))
split_items <- function(x, sep=';') {
  z <- clean(unlist(strsplit(x,sep,fixed=TRUE))); unique(z[nzchar(z)])
}
parse_wos <- function(path) {
  ll <- strsplit(read_utf8(path),'\n',fixed=TRUE)[[1]];ll<-sub('\r$','',ll)
  starts <- grep('^@[A-Za-z]+\\s*\\{',ll,perl=TRUE)
  ends <- c(starts[-1]-1,length(ll))
  out <- vector('list',length(starts))
  for (i in seq_along(starts)) {
    block <- ll[starts[i]:ends[i]]
    at <- grep('^[A-Za-z][A-Za-z0-9-]*\\s*=\\s*\\{',block,perl=TRUE)
    nextat <- c(at[-1]-1,length(block))
    rr <- list()
    for (j in seq_along(at)) {
      label <- sub('\\s*=.*$','',block[at[j]])
      v <- paste(block[at[j]:nextat[j]],collapse=' ')
      v <- sub('^[^{]*\\{','',v)
      v <- sub('\\},?\\s*\\}\\s*$','',v,perl=TRUE)
      v <- sub('\\},?\\s*$','',v,perl=TRUE)
      rr[[label]] <- clean(v)
      if(label=='Cited-References') {
        q <- block[at[j]:nextat[j]]
        q[1] <- sub('^[^{]*\\{','',q[1])
        q[length(q)] <- sub('\\},?\\s*\\}?[[:space:]]*$','',q[length(q)],perl=TRUE)
        rr$CR_lines <- clean(q[nzchar(clean(q))])
      }
    }
    rr$entry_id <- sub('^[^{]*\\{\\s*([^,]+),.*$','\\1',block[1])
    out[[i]] <- rr
  }
  out
}
getv <- function(r,k) if(is.null(r[[k]])) '' else r[[k]]
