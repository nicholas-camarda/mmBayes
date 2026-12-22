#include <Rcpp.h>
using namespace Rcpp;

// Research only. Enumerate moves in the same order as best_set_move.
// Accumulate only changed game contributions for each candidate.
// [[Rcpp::export]]
IntegerVector move94(IntegerMatrix outcomes, IntegerVector pick, IntegerVector score,
                     IntegerVector other, List eligible, IntegerVector parent,
                     IntegerVector leaf, IntegerVector weights) {
    int m=pick.size(), n=outcomes.nrow();
    if(n!=score.size() || n!=other.size() || m!=outcomes.ncol() ||
       m!=parent.size() || m!=weights.size() || m!=eligible.size() || !n)
        stop("Invalid dimensions");
    std::vector<int> delta(n), best(pick.begin(),pick.end()), change;
    int bestGain=0;
    for(int g=0;g<m;++g) {
        IntegerVector teams=eligible[g];
        for(int t: teams) {
            if(t==pick[g]) continue;
            if(t<=0 || t>leaf.size()) stop("Invalid team");
            change.clear();
            int j=leaf[t-1]-1;
            while(true) {
                if(j<0 || j>=m) stop("Invalid path");
                if(pick[j]!=t) change.push_back(j);
                if(j==g) break;
                if(parent[j]<=j+1) stop("Invalid tree");
                j=parent[j]-1;
            }
            j=parent[g]-1;
            while(j>=0) {
                if(j>=m) stop("Invalid parent");
                if(pick[j]!=pick[g]) break;
                change.push_back(j);
                if(parent[j]!=0 && parent[j]<=j+1) stop("Cyclic path");
                j=parent[j]-1;
            }
            std::fill(delta.begin(),delta.end(),0);
            for(int k: change) {
                const int *col=outcomes.begin()+k*n;
                int before=pick[k], w=weights[k];
                for(int i=0;i<n;++i) delta[i]+=w*((col[i]==t)-(col[i]==before));
            }
            int gain=0;
            const int *s=score.begin(), *o=other.begin();
            for(int i=0;i<n;++i) gain+=std::max(s[i]+delta[i],o[i])-std::max(s[i],o[i]);
            if(gain>bestGain) {
                bestGain=gain;
                std::copy(pick.begin(),pick.end(),best.begin());
                for(int k:change) best[k]=t;
            }
        }
    }
    return wrap(best);
}
