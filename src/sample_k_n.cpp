#include <Rcpp.h>
#include <iostream>
#include <vector>
#include <random>
#include <algorithm>

using namespace Rcpp;
//' Generates a vector of filled-in numbers 
//' 
//' `sample_k_n` returns a vector of size `n` of random integers of range 1 ... `k`. 
//' 
//' @param k 
//' @param n
//' @return Vector of random integers length as `n` of samples with replacement from range 1 ... `k`.
//' @export
// [[Rcpp::export]]
 IntegerVector sample_k_n(int k, int n) {
  
  if (k <= 0 || n<=0)
    Rcpp::stop("k and n have to be strictly positive integers!");
  
  // 1. Seed the random number engine
  std::random_device rd;
  std::mt19937 gen(rd());
  
  // 2. Define the inclusive range [min_val, max_val]
  std::uniform_int_distribution<int> dist(0, k - 1);
  
  // 3. Create the vector and fill it with random numbers
  std::vector<int> vec(n);
  std::generate(vec.begin(), vec.end(), [&]() { return dist(gen); });
  
  return Rcpp::wrap(vec);
}


