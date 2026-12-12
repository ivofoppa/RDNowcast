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
 NumericMatrix Test06(DataFrame data, Date recentRef, int maxdelay = 25, String reference_date = "reference_date", 
                      String report_date = "report_date",int nsamples = 100000) {
   
   DateVector evdates0 = data[reference_date], rpdates0 = data[report_date];
   
   double alpha, beta, prod;
   
   int tau = maxdelay + 2;
   
   IntegerMatrix smpleMat(nsamples,tau);
   NumericMatrix pMatFinal(nsamples,tau - 1);
   IntegerVector lag0(evdates0.length());
   // Date week;
   for (int k=0; k < evdates0.length(); k++) {
     lag0(k) = int(rpdates0(k) - evdates0(k));
     if(lag0[k]>maxdelay) {
       lag0[k] = maxdelay + 1;
     }
   }
   
   IntegerMatrix offsetTable((tau - 1),2);
   
   int recentRefDay=recentRef.getWeekday(), dateDay;
   
   dateDay = recentRefDay;
   
   for(int k=0; k<(tau - 1); k++) {
     offsetTable((tau - 2) + -k,0) = k;
     offsetTable(k,1) = dateDay;
     
     dateDay--;
     
     if(dateDay==0) {
       dateDay = 7;
     } 
   }
   
   IntegerVector lag(lag0[(evdates0 <= recentRef) & (rpdates0 <= recentRef)]);
   DateVector evdates(evdates0[(evdates0 <= recentRef) & (rpdates0 <= recentRef)]), rpdates(rpdates0[(evdates0 <= recentRef) & (rpdates0 <= recentRef)]);
   IntegerMatrix ntMat(7,tau), NtMat(7,tau);
   //  
   //  
   IntegerVector wdays(evdates.length());
   List pMatList(7), gMatList(7);
   //  
   for (int k=0; k < evdates.length(); k++) {
     wdays(k) = Date(evdates[k]).getWeekday();
   }
   //  
   // for(int n=0; n<7; n++) {
   int n = 3;
   //  
   NumericMatrix pMat(nsamples,tau - 1);
   int Ntcnt = 0, ntcnt;
   NumericMatrix gMat(nsamples,tau);
   
   for(int k = 0; k < tau; k++) {
     // int k = 1;
     
     if(k==0) {
       for (int n=0; n<nsamples; n++) {
         gMat(n,k) = 1;
       }
       
     } else {
       DateVector evsubsub(evdates[(wdays==(n + 1)) & (lag==k)]), evDayLag = sort_unique(evsubsub), evDayLagFull;
       
       for(DateVector::iterator d = evDayLag.begin(); d != evDayLag.end(); d++) {
         Date day = Date(*d);
         
         IntegerVector lagsub(lag[(wdays==(n+1)) & (evdates==day) & (lag==k)]);
         if(lagsub.length()>0) {
           evDayLagFull.push_back(day);
         }
       }
       
       IntegerVector ntVec, NtVec;
       
       if(evDayLagFull.length()>0) {
         
         for(DateVector::iterator e = evDayLagFull.begin(); e != evDayLagFull.end(); e++) {
           Date day = Date(*e);
           IntegerVector lagntsub(lag[(wdays==(n+1)) & (evdates==day) & (lag==k)]),
             lagNtsub(lag[(wdays==(n+1)) & (evdates==day) & (lag<=k)]);
           ntVec.push_back(lagntsub.length());
           NtVec.push_back(lagNtsub.length());
         }
       }
       
       IntegerVector full_index(ntVec.length());
       
       for(int m=0; m<full_index.length(); m++){
         full_index(m) = m;
       }
       
       IntegerVector smple = sample(full_index,nsamples);
       int sind;
       
       for (int n=0; n<nsamples; n++) {
         sind = smple(n);
         alpha = ntVec(sind) + 1;
         beta = NtVec(sind) - ntVec(sind) + 1;
         gMat(n,k) = R::rbeta(alpha,beta);
       }
     }
     
     // gMatList(n) = gMat;
     // 
     // 
     // for(int k=0; k<nsamples; k++) {
     //   for(int l=0; l<(tau - 1); l++) {
     //     prod = 1;
     //     for(int m=l+1; m<tau; m++) {
     //       prod *= (1 - gMat(k,m));
     //     }
     //     pMat(k,l) = prod;
     //   }
     // }
     // pMatList(n) = pMat;
   }
   
   // int tabpos;
   // 
   // for(int k=0; k<(tau - 1); k++) {
   // 
   //   tabpos = offsetTable(k,0);
   //   dateDay = offsetTable(k,1);
   //   NumericMatrix pMat = pMatList(dateDay - 1);
   //   pMatFinal( _ ,tabpos) = pMat( _ ,k);
   // }
   // return pMatList;
   return gMat;
 }
