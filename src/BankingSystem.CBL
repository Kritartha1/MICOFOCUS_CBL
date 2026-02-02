
      $set ooctrl(+p)
       class-id. BankingSystem, inherits from olebase-e.

       class-control.
         olebase-e is class "olebase-e"
         .

       working-storage section.

       copy mfole.

       copy adotypelib.

       01 AccountNumber        pic x(12).
       01 AccountHolder        pic x(40).
       01 CurrentBalance       pic 9(10)v99 value 50000.00.
       01 PreviousBalance      pic 9(10)v99.
       01 WithdrawalAmount     pic 9(10)v99.
       01 DepositAmount        pic 9(10)v99.
       01 TransactionFee       pic 9(5)v99 value 50.00.
       01 MinimumBalance       pic 9(10)v99 value 1000.00.
       01 TransactionStatus    pic x(30).
       01 TransactionDate      pic x(10).
       01 TransactionTime      pic x(8).
       01 TransactionCount     pic 999 value 0.
       01 LastTransactionAmount pic 9(10)v99.
       01 DailyWithdrawalLimit  pic 9(10)v99 value 100000.00.
       01 DailyWithdrawn       pic 9(10)v99 value 0.


       object.
       object-storage section.

  
       method-id. CheckBalance.
       linkage section.

       01 AccountNum           pic x(12).
       01 AvailableBalance     pic 9(10)v99.
       01 TransStatus          pic x(30).

       procedure division using by reference AccountNum
                                by reference AvailableBalance
                                by reference TransStatus.

         move AccountNum to AccountNumber
         move CurrentBalance to AvailableBalance
         move "Balance Check Successful" to TransStatus
         move function current-date to TransactionDate
         move function current-time to TransactionTime
         add 1 to TransactionCount
         exit method.
       end method CheckBalance.


       method-id. CashWithdrawal.
       linkage section.

       01 AccountNum           pic x(12).
       01 WithdrawAmount       pic 9(10)v99.
       01 RemainingBalance     pic 9(10)v99.
       01 TransStatus          pic x(30).
       01 ProcessStatus        pic x(1).

       procedure division using by reference AccountNum
                                by reference WithdrawAmount
                                by reference RemainingBalance
                                by reference TransStatus
                                by reference ProcessStatus.

         move AccountNum to AccountNumber
         move WithdrawAmount to WithdrawalAmount
         move PreviousBalance to CurrentBalance
         
         if WithdrawalAmount > DailyWithdrawalLimit - DailyWithdrawn
           move "Withdrawal Exceeds Daily Limit" to TransStatus
           move "0" to ProcessStatus
           
         end-if
         
         if WithdrawalAmount > CurrentBalance - MinimumBalance
           move "Insufficient Balance" to TransStatus
           move "0" to ProcessStatus
          
         end-if
         
         subtract WithdrawalAmount from CurrentBalance
         subtract TransactionFee from CurrentBalance
         add WithdrawalAmount to DailyWithdrawn
         move CurrentBalance to RemainingBalance
         move "Withdrawal Successful" to TransStatus
         move "1" to ProcessStatus
         move WithdrawalAmount to LastTransactionAmount
         add 1 to TransactionCount
         
         exit method.
       end method CashWithdrawal.


       method-id. CashCredit.
       linkage section.

       01 AccountNum           pic x(12).
       01 DepositAmt           pic 9(10)v99.
       01 UpdatedBalance       pic 9(10)v99.
       01 TransStatus          pic x(30).
       01 ProcessStatus        pic x(1).

       procedure division using by reference AccountNum
                                by reference DepositAmt
                                by reference UpdatedBalance
                                by reference TransStatus
                                by reference ProcessStatus.

         move AccountNum to AccountNumber
         move DepositAmt to DepositAmount
         move PreviousBalance to CurrentBalance
         
         if DepositAmount <= 0
           move "Invalid Deposit Amount" to TransStatus
           move "0" to ProcessStatus
           
         end-if
         
         add DepositAmount to CurrentBalance
         move CurrentBalance to UpdatedBalance
         move "Deposit Successful" to TransStatus
         move "1" to ProcessStatus
         move DepositAmount to LastTransactionAmount
         move 0 to DailyWithdrawn
         add 1 to TransactionCount
         
         exit method.
       end method CashCredit.


       method-id. GetTransactionHistory.
       linkage section.

       01 AccountNum           pic x(12).
       01 TotalTransactions    pic 999.
       01 LastTransaction      pic 9(10)v99.
       01 HistoryStatus        pic x(30).

       procedure division using by reference AccountNum
                                by reference TotalTransactions
                                by reference LastTransaction
                                by reference HistoryStatus.

         move AccountNum to AccountNumber
         move TransactionCount to TotalTransactions
         move LastTransactionAmount to LastTransaction
         move "Transaction History Retrieved" to HistoryStatus
         
         exit method.
       end method GetTransactionHistory.


       method-id. ResetDailyLimit.
       linkage section.

       01 ResetStatus          pic x(30).

       procedure division using by reference ResetStatus.

         move 0 to DailyWithdrawn
         move "Daily Limit Reset" to ResetStatus
         
         exit method.
       end method ResetDailyLimit.


       end object.

       end class BankingSystem.
