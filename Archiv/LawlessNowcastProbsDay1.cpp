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
 NumericMatrix LawlessNowcastProbsDay(DataFrame data, Date recentRef, int maxdelay = 25, String reference_date = "reference_date", 
              String report_date = "report_date",int nsamples = 100000) {
  
  DateVector evdates0 = data[reference_date], rpdates0 = data[report_date];
  
  double alpha, beta, prod;
  
  int tau = maxdelay + 2;
  
  // NumericMatrix gmat(nsamples,tau);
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
  for(int n=0; n<7; n++) {
    // int n = 3;
    //  
    IntegerVector ntVec(tau), NtVec(tau);
    NumericMatrix pMat(nsamples,tau - 1);
    //  
    //  
    int Ntcnt = 0, ntcnt;
    NumericMatrix gMat(nsamples,tau);
    for(int k = 0; k < tau; k++) {
      DateVector evsubsub(evdates[(wdays==(n + 1)) & (lag==k)]);
      
      ntcnt = evsubsub.length();
      Ntcnt += ntcnt;
      
      ntVec(k) = ntcnt;
      NtVec(k) = Ntcnt;

      alpha = ntVec(k) + 1;
      beta = NtVec(k) - ntVec(k) + 1;
      
      if(k==0) {
        for(int l=0; l<nsamples; l++) {
          gMat(l,k) = 1;
        }
      } else {
        for(int l=0; l<nsamples; l++) {
          gMat(l,k) = R::rbeta(alpha,beta);
        }
      }
    }
    ntMat(n, _ ) = ntVec;
    NtMat(n, _ ) = NtVec;
    
    gMatList(n) = gMat;


    for(int k=0; k<nsamples; k++) {
      for(int l=0; l<(tau - 1); l++) {
        prod = 1;
        for(int m=l+1; m<tau; m++) {
          prod *= (1 - gMat(k,m));
        }
        pMat(k,l) = prod;
      }
    }
    pMatList(n) = pMat;
  }
  
  int tabpos;
  
  for(int k=0; k<(tau - 1); k++) {

    tabpos = offsetTable(k,0);
    dateDay = offsetTable(k,1);
    NumericMatrix pMat = pMatList(dateDay - 1);
    pMatFinal( _ ,tabpos) = pMat( _ ,k);
  }
  // return pMatList;
  return pMatFinal;
 }
