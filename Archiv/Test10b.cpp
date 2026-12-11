#include <Rcpp.h>
#include "funN.h"
using namespace Rcpp;
//[Rcpp::interfaces(cpp)]
//' Generates posterior probabilities for Nowcasting, based on Lawless, 1994.
 //' @description
 //' This function generates posterior completeness probabilities for Nowcasting full numbers, based on the approach of Lawless, 1994.
 //' @param data A data frame containing data, with one column representing event times and one with reporting times. The data should be complete in the sense, that reporting delays no longer play a role. 
 //' @param dateAnal A date, represented in the format "YYYY-mm-dd" that sets the date of analysis; if missing, the most recent report_date + 1 is chosen.
 //' @param week_start An integer, denoting start of the week (1: Sunday); default value is 2 (Monday).
 //' @param maxdelay An integer, expressing the maximum lags to be considered (in weeks).
 //' @param reference_date A string variable representing the name of the column with event dates.
 //' @param report_date A string variable representing the name of the column with reporting dates.
 //' @param nsamples An integer of default 100,000, representing the number of samples from the posterior distributions.
 //' @returns A numerical array, each column representing posterior samples of the completeness distribution for a particular nowcast value. The last column represents the most recent number to be nowcasted. 
 //' @example man/examples/LawlessNowcastProbs_example.R
 //' @export
 // [[Rcpp::export]]
 List Test10(DataFrame data, Date recentRef, int maxdelay = 25,
                      String reference_date = "reference_date", String report_date = "report_date",int nsamples = 100000) {
   
   DateVector evdates0 = data[reference_date], rpdates0 = data[report_date];
   List pmatList(7), gmatList(7);
   
   double alpha, beta;
   
   int tau = maxdelay + 2;
   
   IntegerVector lag0(evdates0.length());
   // Date week;
   for (int k=0; k < evdates0.length(); k++) {
     lag0(k) = int(rpdates0(k) - evdates0(k));
     if(lag0[k]>maxdelay) {
       lag0[k] = maxdelay + 1;
     }
   }
   
   IntegerVector lag(lag0[(evdates0 <= recentRef) & (rpdates0 <= recentRef)]);
   DateVector evdates(evdates0[(evdates0 <= recentRef) & (rpdates0 <= recentRef)]), rpdates(rpdates0[(evdates0 <= recentRef) & (rpdates0 <= recentRef)]);
   //  
   //  
   NumericVector gvec(tau), pvec(maxdelay + 1);
   IntegerVector wdays(evdates.length());
   // List gMatList(7);
   List ntMatList(7), NtMatList(7);
   
   //  
   //  
   for (int k=0; k < evdates.length(); k++) {
     wdays(k) = Date(evdates[k]).getWeekday();
   }
   //  
   for(int n=0; n<7; n++) {
     // int n = 3;
     //  
     DateVector evsub(evdates[wdays==(n + 1)]), dateVec = sort_unique(evsub);
     //  
     //  
     // int k = 2;
     for(int k = 0; k < tau; k++) {
       
       DateVector dateVecFull;
       for(DateVector::iterator d = dateVec.begin(); d != dateVec.end(); d++) {
         
         Date daydate = *d;
         DateVector evlagsub(evdates[(evdates==Date(daydate)) & (lag>=k)]);
         if(evlagsub.length()>0) {
           dateVecFull.push_front(Date(daydate));
         }
       }
       
       IntegerVector ntVec(dateVecFull.length()), NtVec(dateVecFull.length()),dateIndex(dateVecFull.length());
       IntegerMatrix ntMat(dateVecFull.length(),tau), NtMat(dateVecFull.length(),tau);
       
       if(dateVecFull.length()>0) {
         int j = 0;
         
         for(DateVector::iterator d = dateVecFull.begin(); d != dateVecFull.end(); d++) {
           
           Date daydate = *d;
           DateVector evlagsub(evdates0[(evdates0==Date(daydate)) & (lag0<=k)]), evlagsubsub(evdates0[(evdates0==Date(daydate)) & (lag0==k)]);
           
           ntVec(j) = evlagsubsub.length();
           NtVec(j) = evlagsub.length();
           
           dateIndex(j) = j;
           
           j++;
         }
       }
         ntMat( _ ,k) = ntVec;
         NtMat( _ ,k) = NtVec;
       }
       
       // IntegerVector smple = sample(dateIndex, nsamples,true);
       // 
       // for(int l=0; l<nsamples; l++) {
       //   
       //   //   extsmple(l) = smple(l);
       //   // 
       //   alpha = ntVec(0) + 1;
       //   beta = NtVec(0) - ntVec(0) + 1;
       //   // alpha = ntVec(smple(l)) + 1;
       //   // beta = NtVec(smple(l)) - ntVec(smple(l)) + 1;
       //   if(k==0) {
       //     gmat(l,k) = 1;
       //   } else {
       //     gmat(l,k) = R::rbeta(alpha,beta);
       //   }
       // }
  
   ntMatList(n) = ntMat;
   NtMatList(n) = NtMat;
 }
   return gMatList;
 }
 