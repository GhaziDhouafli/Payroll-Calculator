      * ****************************************************************
      * Program     : Payroll Calculator
      *
      * Description : This program calculates gross pay, overtime pay,
      *               tax deductions, and net pay for an employee.
      *
      * History     : Ghazi Dhouafli 21-JUN-2026 Original Version.
      *
      * ****************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. PAYROLL-CALC.
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-EMP-NAME          PIC X(20)   VALUE SPACES.
       01  WS-HOURLY-RATE       PIC 9(3)V99 VALUE 0.00.
       01  WS-HOURS-WORKED      PIC 9(3)V99 VALUE 0.00.
       01  WS-REG-HOURS         PIC 9(3)V99 VALUE 0.00.
       01  WS-OT-HOURS          PIC 9(3)V99 VALUE 0.00.
       01  WS-REG-PAY           PIC 9(5)V99 VALUE 0.00.
       01  WS-OT-PAY            PIC 9(5)V99 VALUE 0.00.
       01  WS-GROSS-PAY         PIC 9(5)V99 VALUE 0.00.
       01  WS-TAX-DEDUCTION     PIC 9(5)V99 VALUE 0.00.
       01  WS-NET-PAY           PIC 9(5)V99 VALUE 0.00.
       01  WS-TAX-RATE          PIC V99     VALUE 0.15. *> 15% Tax Rate

       01  WS-DISP-RATE         PIC $ZZ9.99.
       01  WS-DISP-HOURS        PIC ZZ9.99.
       01  WS-DISP-PAY          PIC $ZZ,ZZ9.99.

       01  WS-CONTINUE          PIC X(1)    VALUE 'Y'.

       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
           DISPLAY "======================================="
           DISPLAY "       EMPLOYEE PAYROLL SYSTEM         "
           DISPLAY "======================================="

           PERFORM RUN-PAYROLL-LOOP UNTIL
               WS-CONTINUE = 'N' OR WS-CONTINUE = 'n'.

           DISPLAY " "
           DISPLAY "Exiting Payroll System. Goodbye!".
           STOP RUN.

       RUN-PAYROLL-LOOP.
           DISPLAY " "
           DISPLAY "Enter Employee Name: " WITH NO ADVANCING.
           ACCEPT WS-EMP-NAME.

           DISPLAY "Enter Hourly Rate: " WITH NO ADVANCING.
           ACCEPT WS-HOURLY-RATE.

           DISPLAY "Enter Hours Worked: " WITH NO ADVANCING.
           ACCEPT WS-HOURS-WORKED.
           PERFORM CALCULATE-PAY.
           PERFORM DISPLAY-PAYSLIP.
           DISPLAY " "
           DISPLAY "Calculate another employee(Y/N):" WITH NO ADVANCING.
           ACCEPT WS-CONTINUE.

       CALCULATE-PAY.

           IF WS-HOURS-WORKED > 40.00
               MOVE 40.00 TO WS-REG-HOURS
               SUBTRACT 40.00 FROM WS-HOURS-WORKED GIVING WS-OT-HOURS
           ELSE
               MOVE WS-HOURS-WORKED TO WS-REG-HOURS
               MOVE 0.00 TO WS-OT-HOURS
           END-IF.

           MULTIPLY WS-REG-HOURS BY WS-HOURLY-RATE GIVING WS-REG-PAY.

           COMPUTE WS-OT-PAY = WS-OT-HOURS * (WS-HOURLY-RATE * 1.5).

           ADD WS-REG-PAY TO WS-OT-PAY GIVING WS-GROSS-PAY.

           MULTIPLY WS-GROSS-PAY BY WS-TAX-RATE GIVING WS-TAX-DEDUCTION.

           SUBTRACT WS-TAX-DEDUCTION FROM WS-GROSS-PAY
               GIVING WS-NET-PAY.

       DISPLAY-PAYSLIP.
           DISPLAY " "
           DISPLAY "======================================="
           DISPLAY "              PAY SLIP                 "
           DISPLAY "======================================="
           DISPLAY "Employee Name:      " FUNCTION TRIM(WS-EMP-NAME)

           MOVE WS-HOURLY-RATE TO WS-DISP-RATE.
           DISPLAY "Hourly Rate:        " WS-DISP-RATE

           MOVE WS-REG-HOURS TO WS-DISP-HOURS.
           DISPLAY "Regular Hours:      " WS-DISP-HOURS

           MOVE WS-OT-HOURS TO WS-DISP-HOURS.
           DISPLAY "Overtime Hours:     " WS-DISP-HOURS

           DISPLAY "---------------------------------------"

           MOVE WS-REG-PAY TO WS-DISP-PAY.
           DISPLAY "Regular Pay:        " WS-DISP-PAY

           MOVE WS-OT-PAY TO WS-DISP-PAY.
           DISPLAY "Overtime Pay (1.5x):" WS-DISP-PAY

           MOVE WS-GROSS-PAY TO WS-DISP-PAY.
           DISPLAY "Gross Salary:       " WS-DISP-PAY

           MOVE WS-TAX-DEDUCTION TO WS-DISP-PAY.
           DISPLAY "Taxes Deducted (15%):" WS-DISP-PAY

           DISPLAY "---------------------------------------"

           MOVE WS-NET-PAY TO WS-DISP-PAY.
           DISPLAY "Net Pay:            " WS-DISP-PAY
           DISPLAY "=======================================".
