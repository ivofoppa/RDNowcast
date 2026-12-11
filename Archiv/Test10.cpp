#include <Rcpp.h>
#include "funN.h"
using namespace Rcpp;
//[Rcpp::interfaces(cpp)]
//' Generates posterior probabilities for Nowcasting, based on Lawless, 1994.
//' @description
//' This function generates posterior completeness probabilities for Nowcasting full numbers, based on the approach of Lawless, 1994.
//' @param data A data frame containing data, with one column representing event times and one with reporting times. The data should be complete in the sense, that reporting delays no longer play a role. 
//' @param recentRef A date, represented in the format "YYYY-mm-dd" that sets the date of the most recent event_date.
//' @param week_start An integer, denoting start of the week (1: Sunday); default value is 2 (Monday).
//' @param maxdelay An integer, expressing the maximum lags to be considered (in weeks).
//' @param reference_date A string variable representing the name of the column with event dates.
//' @param report_date A string variable representing the name of the column with reporting dates.
//' @param nsamples An integer of default 100,000, representing the number of samples from the posterior distributions.
//' @returns A numerical array, each column representing posterior samples of the completeness distribution for a particular nowcast value. The last column represents the most recent number to be nowcasted. 
//' @example man/examples/LawlessNowcastProbs_example.R
//' @export
 // [[Rcpp::export]]
 IntegerVector Test10(DataFrame data, Date recentRef, int maxdelay, int nsamples, String unit = "week", int week_start = 2,
                      String reference_date = "reference_date", String report_date = "report_date") {
   
   // List pmatList(7), gmatList(7);
   
   DateVector evdates0 = data[reference_date], rpdates0 = data[report_date];
   
   double alpha, beta;
   
   int tau = maxdelay + 2;
   
   IntegerVector IndexVector(evdates0.size());
   // Date week;
   int cnt = 0;
   for (int k=0; k < evdates0.size(); k++) {
     if((double(evdates0(k)) <= double(recentRef)) & (double(rpdates0(k)) <= double(recentRef))) {
       IndexVector(k) = 1;
       cnt++;
     } else {
       IndexVector(k) = 0;
     }
   }

   IntegerVector lag(cnt), wdays(cnt);
   DateVector evdates(cnt), evWeekdates(cnt), rpdates(cnt), rpWeekdates(cnt);
   Date week1, week2, day;
   
   if(unit=="day") {
     int l = 0;
     for (int k=0; k < evdates0.size(); k++) {
       if(IndexVector(k)==1) {
         lag(l) = int(rpdates0(k) - evdates0(k));
         if(lag(l)>maxdelay) {
           lag(l) = maxdelay + 1;
         }
         evdates(l) = evdates0(k);
         rpdates(l) = rpdates0(k);
         day = Date(evdates(k));
         wdays(l) = day.getWeekday();
         l++;
       }
     }
   } else if(unit=="week") {
     int l = 0;
     for (int k=0; k < evdates0.size(); k++) {
       if(IndexVector(k)==1) {
         week1 = Date(evdates0(k));
         while(week1.getWeekday()!=week_start) {
           week1 = Date(week1 + -1);
         }
         evWeekdates(l) = week1;
         
         week2 = Date(rpdates0(k));
         while(week2.getWeekday()!=week_start) {
           week2 = Date(week2 + -1);
         }
         rpWeekdates(l) = week2;
         
         lag(l) = int(week2 - week1)/7;
         if(lag(l)>maxdelay) {
           lag(l) = maxdelay + 1;
         }
         evdates(l) = evdates0(k);
         rpdates(l) = rpdates0(k);
         l++;
       }
     }
   }
   
   // NumericVector gvec(tau), pvec(maxdelay + 1);
   // 
   // // for(int n=0; n<7; n++) {
   // int n = 3;
   // 
   // NumericMatrix gmat(nsamples,tau),pmat(nsamples,tau - 1);
   // // DateVector evsub(lag[(lag<=k) & (wdays==(n + 1))]), dateVec = sort_unique(evsub), dateVecFull;
   //    // for(int k = 0; k < tau; k++) {
   // 
   // int k = 1; 
   // DateVector evsub(evdates[(wdays==(n + 1)) & (lag==k)]), dateVecFull = sort_unique(evsub);
   // // for(DateVector::iterator d = dateVec.begin(); d != dateVec.end(); d++) {
   //   
   //   Date daydate = *d;
   //   DateVector evlagsub(evdates[(evdates==Date(daydate)) & (lag>=k)]);
   //   if(evlagsub.size()>0) {
   //     dateVecFull.push_front(Date(daydate));
   //   }
   // }
   
   // IntegerVector ntVec(dateVecFull.size()), NtVec(dateVecFull.size()),dateIndex(dateVecFull.size());
   // 
   // if(dateVecFull.size()>0) {
   //   int j = 0;
   //   
   //   for(DateVector::iterator d = dateVecFull.begin(); d != dateVecFull.end(); d++) {
   //     
   //     Date daydate = *d;
   //     DateVector evlagsub(evdates0[(evdates0==Date(daydate)) & (lag0<=k)]), evlagsubsub(evdates0[(evdates0==Date(daydate)) & (lag0==k)]);
   //     
   //     ntVec(j) = evlagsubsub.size();
   //     NtVec(j) = evlagsub.size();
   //     
   //     dateIndex(j) = j;
   //     
   //     j++;
   //   }
   // }
   // 
   // IntegerVector smple = sample(dateIndex, nsamples, true);
   // 
   // for(int l=0; l<nsamples; l++) {
   //   
   //   alpha = ntVec(smple(l)) + 1;
   //   beta = NtVec(smple(l)) - ntVec(smple(l)) + 1;
   //   gmat(l,k) = R::rbeta(alpha,beta);
   // }
   // 
   // }
   
  return lag;
 }
 