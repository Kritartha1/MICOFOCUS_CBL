$set ooctrl(+p)
       class-id. TransactionManager, inherits from olebase-e.

       class-control.
         olebase-e is class "olebase-e"
         .

       working-storage section.

       copy mfole.

       copy adotypelib.

       01 TransactionID        pic x(16).
       01 SenderAccount        pic x(12).
       01 ReceiverAccount      pic x(12).
       01 TransferAmount       pic 9(10)v99.
       01 TransactionType      pic x(20).
       01 TransactionDateTime  pic x(20).
       01 TransactionReference pic x(30).
       01 ProcessingFee        pic 9(5)v99 value 25.00.
       01 TotalAmount          pic 9(10)v99.
       01 TransactionSuccess   pic x(1).
       01 ErrorMessage         pic x(50).
       01 TransactionCount     pic 9(6) value 0.
       01 PendingTransactions  pic 9(5) value 0.
       01 CompletedTransactions pic 9(5) value 0.
       01 FailedTransactions   pic 9(5) value 0.
       01 DailyTransactionLimit pic 9(6) value 10.
       01 DailyTransactionCount pic 9(6) value 0.
       01 TransactionStatus    pic x(30).
       01 VerificationCode     pic x(6).
       01 ReceiptNumber        pic x(10).
       01 ConversionRate       pic 9(3)v99.
       01 CurrencyType         pic x(3).


       object.
       object-storage section.

  
       method-id. FundsTransfer.
       linkage section.

       01 SenderAcct          pic x(12).
       01 ReceiverAcct        pic x(12).
       01 TransferAmt         pic 9(10)v99.
       01 TransRefNo          pic x(30).
       01 TransStatus         pic x(30).
       01 ReceiptNo           pic x(10).
       01 TransSuccess        pic x(1).

       procedure division using by reference SenderAcct
                                by reference ReceiverAcct
                                by reference TransferAmt
                                by reference TransRefNo
                                by reference TransStatus
                                by reference ReceiptNo
                                by reference TransSuccess.

         move SenderAcct to SenderAccount
         move ReceiverAcct to ReceiverAccount
         move TransferAmt to TransferAmount
         move TransRefNo to TransactionReference
         
         if DailyTransactionCount >= DailyTransactionLimit
           move "Daily Transfer Limit Exceeded" to TransStatus
           move "0" to TransSuccess
           move ErrorMessage to TransStatus
           
         end-if
         
         add TransferAmount to ProcessingFee giving TotalAmount
         
         move function concatenate(
           "TRANS-" function current-date) to TransactionID
         move "Funds Transfer" to TransactionType
         move "Pending" to TransactionStatus
         add 1 to TransactionCount
         add 1 to DailyTransactionCount
         add 1 to PendingTransactions
         move TransactionID to ReceiptNo
         move "Transfer Initiated Successfully" to TransStatus
         move "1" to TransSuccess
         
         exit method.
       end method FundsTransfer.


       method-id. BillPayment.
       linkage section.

       01 PayerAcct           pic x(12).
       01 PayeeID             pic x(12).
       01 BillAmount          pic 9(10)v99.
       01 BillerName          pic x(40).
       01 PaymentRef          pic x(30).
       01 PaymentStatus       pic x(30).
       01 TransSuccess        pic x(1).

       procedure division using by reference PayerAcct
                                by reference PayeeID
                                by reference BillAmount
                                by reference BillerName
                                by reference PaymentRef
                                by reference PaymentStatus
                                by reference TransSuccess.

         move PayerAcct to SenderAccount
         move PayeeID to ReceiverAccount
         move BillAmount to TransferAmount
         move BillerName to TransactionReference
         
         if BillAmount <= 0
           move "Invalid Bill Amount" to PaymentStatus
           move "0" to TransSuccess
           
         end-if
         
         move "Bill Payment" to TransactionType
         add ProcessingFee to BillAmount giving TotalAmount
         move function concatenate(
           "BILL-" function current-date) to TransactionID
         add 1 to TransactionCount
         add 1 to CompletedTransactions
         move "Bill Payment Successful" to PaymentStatus
         move "1" to TransSuccess
         move TransactionID to PaymentRef
         
         exit method.
       end method BillPayment.


       method-id. RequestMoneyTransfer.
       linkage section.

       01 InitiatorAcct       pic x(12).
       01 ReceiverAcct        pic x(12).
       01 RequestAmount       pic 9(10)v99.
       01 RequestPurpose      pic x(50).
       01 RequestStatus       pic x(30).
       01 RequestID           pic x(16).

       procedure division using by reference InitiatorAcct
                                by reference ReceiverAcct
                                by reference RequestAmount
                                by reference RequestPurpose
                                by reference RequestStatus
                                by reference RequestID.

         move InitiatorAcct to SenderAccount
         move ReceiverAcct to ReceiverAccount
         move RequestAmount to TransferAmount
         move RequestPurpose to TransactionReference
         
         move function concatenate(
           "MREQ-" function current-date) to TransactionID
         move "Money Request" to TransactionType
         move "Pending" to TransactionStatus
         add 1 to TransactionCount
         add 1 to PendingTransactions
         move TransactionID to RequestID
         move "Money Request Sent Successfully" to RequestStatus
         
         exit method.
       end method RequestMoneyTransfer.


       method-id. ScheduledPayment.
       linkage section.

       01 AccountNum          pic x(12).
       01 PaymentAmt          pic 9(10)v99.
       01 ScheduleDate        pic x(10).
       01 PaymentDescript     pic x(50).
       01 ScheduleStatus      pic x(30).
       01 ScheduleID          pic x(16).

       procedure division using by reference AccountNum
                                by reference PaymentAmt
                                by reference ScheduleDate
                                by reference PaymentDescript
                                by reference ScheduleStatus
                                by reference ScheduleID.

         move AccountNum to SenderAccount
         move PaymentAmt to TransferAmount
         move ScheduleDate to TransactionDateTime
         move PaymentDescript to TransactionReference
         
         move "Scheduled Payment" to TransactionType
         move "Scheduled" to TransactionStatus
         move function concatenate(
           "SCHED-" function current-date) to TransactionID
         add 1 to TransactionCount
         move TransactionID to ScheduleID
         move "Payment Scheduled Successfully" to ScheduleStatus
         
         exit method.
       end method ScheduledPayment.


       method-id. TransactionReversal.
       linkage section.

       01 OriginalTransID     pic x(16).
       01 ReversalReason      pic x(50).
       01 ReversalStatus      pic x(30).
       01 RefundAmount        pic 9(10)v99.

       procedure division using by reference OriginalTransID
                                by reference ReversalReason
                                by reference ReversalStatus
                                by reference RefundAmount.

         move OriginalTransID to TransactionID
         move ReversalReason to ErrorMessage
         move "Transaction Reversal" to TransactionType
         
         if PendingTransactions > 0
           subtract 1 from PendingTransactions
           add 1 to CompletedTransactions
           move RefundAmount to TransferAmount
           move "Reversal Successful" to ReversalStatus
         else
           move "No Pending Transactions to Reverse" 
             to ReversalStatus
         end-if
         
         exit method.
       end method TransactionReversal.


       method-id. GetTransactionStatus.
       linkage section.

       01 QueryTransID        pic x(16).
       01 CurrentStatus       pic x(30).
       01 StatusTransAmount   pic 9(10)v99.
       01 StatusTransType     pic x(20).

       procedure division using by reference QueryTransID
                                by reference CurrentStatus
                                by reference StatusTransAmount
                                by reference StatusTransType.

         move QueryTransID to TransactionID
         move TransactionStatus to CurrentStatus
         move TransferAmount to StatusTransAmount
         move TransactionType to StatusTransType
         
         exit method.
       end method GetTransactionStatus.


       method-id. GenerateTransactionReport.
       linkage section.

       01 ReportType          pic x(20).
       01 TotalTransCount     pic 9(6).
       01 SuccessfullTrans    pic 9(5).
       01 PendingTrans        pic 9(5).
       01 FailedTrans         pic 9(5).
       01 ReportStatus        pic x(30).

       procedure division using by reference ReportType
                                by reference TotalTransCount
                                by reference SuccessfullTrans
                                by reference PendingTrans
                                by reference FailedTrans
                                by reference ReportStatus.

         move TransactionCount to TotalTransCount
         move CompletedTransactions to SuccessfullTrans
         move PendingTransactions to PendingTrans
         move FailedTransactions to FailedTrans
         move ReportType to TransactionType
         move "Report Generated Successfully" to ReportStatus
         
         exit method.
       end method GenerateTransactionReport.


       end object.

       end class TransactionManager.
