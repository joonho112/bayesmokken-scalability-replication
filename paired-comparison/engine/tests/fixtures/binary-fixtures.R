# Explicit deterministic binary response counts, weights, and draw vectors.
# No seed or RNG calls; not a DGP sample.
v4_fixtures <- local({
 patterns<-as.matrix(expand.grid(x1=0:1,x2=0:1,x3=0:1));storage.mode(patterns)<-'double'
 counts<-c(8,2,4,3,6,5,7,15)
 regular<-patterns[rep(seq_len(8),counts),,drop=FALSE]
 # Identical rows/patterns need not imply identical margins; tied fixture has
 # equal column sums but different binary columns.
 tied<-rbind(c(0,0,0),c(1,1,1),c(1,0,0),c(0,1,0),c(0,0,1),c(1,1,0),c(1,0,1),c(0,1,1))
 constant_item<-cbind(regular,constant=0)
 zero_denominator<-matrix(0,6,3)
 one_varying<-cbind(c(0,1,0,1,0,1),0,1)
 negative<-rbind(c(1,0),c(0,1),c(0,1),c(0,1))
 perfect<-rbind(matrix(0,8,3),matrix(1,8,3))
 weights<-function(n) rbind(rep(1/n,n),seq_len(n)/sum(seq_len(n)),rev(seq_len(n))/sum(seq_len(n)),c(0,rep(1/(n-1),n-1)))
 # Synthetic deterministic draw vector used only for endpoint/BCa algebra.
 # It is not presented as an actual random bootstrap sample.
 draws<-seq(-0.4,0.7,length.out=2000)
 list(X=list(regular=regular,tied=tied,constant_item=constant_item,zero_denominator=zero_denominator,one_varying=one_varying,negative=negative,perfect=perfect),weights=weights,synthetic_draws=draws)
})
