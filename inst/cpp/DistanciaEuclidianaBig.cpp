//' Calcula distancia euclidiana para large dataset
 //' 
 //' @param mat Matriz de valores
 //' 
 //' @return Distancia euclidiana
 //' @export
 //' 
 //' @examples
 //' 
#include <Rcpp.h>
using namespace Rcpp;
using namespace std;
 
// [[Rcpp::export]] 
NumericMatrix DistanciaEuclidianaBig(NumericMatrix mat){
   
   int n = mat.nrow();
   
   NumericMatrix out(n, n);
   
   for(int i = 0; i < n; i++){
     
     for(int j = i; j < n; j++){
       
       double dist = sqrt(pow(mat(i, 0) - mat(j, 0), 2) + pow(mat(i, 1) - mat(j, 1), 2));
       
       out(i, j) = dist;
       
       out(j, i) = dist;
     }
   }
   
   return out;
}
