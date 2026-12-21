#include <Rcpp.h>
using namespace Rcpp;

// Advance the odds by exp(step * gap) on a regular grid. Each row
// represents one shared tournament draw. Accumulate first and second moments.
// [[Rcpp::export]]
NumericMatrix integrate_grid(NumericMatrix gap, double start, double step, int count) {
    if (count < 2 || step <= 0 || gap.nrow()<1 || gap.ncol()<1) stop("Invalid grid");
    NumericMatrix ans(count,2);
    std::vector<double> odds(gap.ncol()), ratio(gap.ncol());
    for(int i=0;i<gap.nrow();++i) {
        if(i%1000==0) checkUserInterrupt();
        for(int j=0;j<gap.ncol();++j) {
            odds[j]=std::exp(-start*gap(i,j));
            ratio[j]=std::exp(-step*gap(i,j));
        }
        for(int k=0;k<count;++k) {
            double denominator=1;
            for(int j=0;j<gap.ncol();++j) {
                denominator *= 1+odds[j];
                odds[j] *= ratio[j];
            }
            double w=1/denominator;
            ans(k,0)+=w;
            ans(k,1)+=w*w;
        }
    }
    for(int k=0;k<count;++k) {
        ans(k,1)=ans(k,0)*ans(k,0)/ans(k,1);
        ans(k,0)=std::log(ans(k,0)/gap.nrow());
        if(!std::isfinite(ans(k,0)) || !std::isfinite(ans(k,1))) stop("Grid outside numeric range");
    }
    return ans;
}
