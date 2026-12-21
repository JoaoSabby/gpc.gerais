//' Recontagem a cada zero encontrado no vetor 
//'
//' @param 
//'
//' @return Ranking de recontagens
//' @export
//'
//' @examples

#include <Rcpp.h>
using namespace Rcpp;
using namespace std;

// [[Rcpp::export]]
IntegerVector RankReCountZeroC(IntegerVector x){
  
  int xLength = x.length();
  IntegerVector rankCount(xLength);
  
  int contador = 0;
  
  for(int i = 0; i < xLength; i++)
  {
    if(x[i] == 0)
    {
      contador = 0;
    }
    else
    {
      contador++;
    }
    
    rankCount[i] = contador;
  }
  
  return rankCount;
}
