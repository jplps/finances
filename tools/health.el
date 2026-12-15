;;; health.el --- Ledger cash against the bank's  -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'db)
(require 'bank)
(require 'accounts)
(require 'cashflow)

(defun fin-health--bank-cash (year month)
  "Signed cents all bank accounts gained in YEAR-MONTH, card bill payments
left out."
  (let ((total 0))
    (dolist (r (fin-db-query "SELECT type, amount, description FROM bank_txn
                               WHERE strftime('%Y-%m', date) = printf('%04d-%02d', ?, ?)"
                             (list year month))
               total)
      (pcase-let ((`(,type ,amount ,desc) r))
        (unless (cl-some (lambda (re) (and re (string-match-p re desc)))
                         (list fin-bank-bill-paid-regexp fin-bank-bill-received-regexp))
          (cl-incf total (if (equal type "in") amount (- amount))))))))

(defun fin-health-cash (year month)
  "(LEFT CASH) of YEAR-MONTH: ledger income less spending less what the bank
moved into savings, and the cash the bank accounts gained.  They match when
the ledger holds the month's flows."
  (pcase-let ((`(,_ ,in ,out ,_) (nth (1- month) (fin-cashflow--year-months year))))
    (list (- (or in 0) (or out 0) (fin-accounts--bank-saved (format "%04d-%02d" year month)))
          (fin-health--bank-cash year month))))

(provide 'health)
;;; health.el ends here
