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
 List Test8(DataFrame data, Date dateAnal, int week_start = 2, 
            int maxdelay = 25,
            String reference_date = "reference_date", String report_date = "report_date",int nsamples = 100000) {
   
   DateVector evdates0 = data[reference_date], rpdates0 = data[report_date];
   List pmatList(7);
   
   double alpha, beta;
   
   int tau = maxdelay + 2;
   
   Date weekstrt = dateAnal;
   
   while(weekstrt.getWeekday()!=week_start) {
     weekstrt = Date(weekstrt + -1);
   }
   
   DateVector evdates(evdates0[(evdates0 < weekstrt) & (rpdates0 < weekstrt)]);;
   DateVector rpdates(rpdates0[(evdates0 < weekstrt) & (rpdates0 < weekstrt)]);;
   
   // double alpha, beta;
   
   IntegerVector lag(evdates.length()), wdays(evdates.length()), ntvec(tau), Ntvec(tau);
   NumericVector gvec(tau), pvec(tau);
   NumericMatrix gmat(nsamples,tau), pmat(nsamples,tau);
   
   // Date week;
   for (int k=0; k < evdates.length(); k++) {
     lag(k) = int(rpdates(k) - evdates(k));
     if (lag(k) > maxdelay) {
       lag(k) = maxdelay + 1;
     }
     wdays(k) = Date(evdates(k)).getWeekday();
   }
   
   for(int n=0; n<7; n++) {
     for(int k = 0; k < tau; k++) {
       // DateVector weeks_sub = sort_unique();
       IntegerVector lagsub(lag[(lag<=k) & (wdays==(n + 1))]), lagsubsub(lag[(lag==k) & (wdays==3)]);
       Ntvec(k) = lagsub.length();
       ntvec(k) = lagsubsub.length();
     }
     
     double gprod; 
     for(int k=0; k<tau; k++) {
       
       alpha = ntvec(k) + 1;
       beta = Ntvec(k) - ntvec(k) + 1;
       for (int l=0; l < nsamples; l++) {
         gmat(l,k) = R::rbeta(alpha,beta);
       }
     }
     
     for (int i=0; i < nsamples; i++) {
       for (int k=0; k<tau; k++) {
         gprod = 1;
         for (int l=k+1; l<tau; l++) {
           gprod *= (1 - gmat(i,l));
         }
         pmat(i,k) = gprod;
       }
     }
     pmatList(n) = pmat;
   }
   return pmatList;
 }