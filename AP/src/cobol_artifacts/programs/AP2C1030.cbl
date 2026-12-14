       IDENTIFICATION DIVISION.
       PROGRAM-ID. AP2C1030.
      *Persistencia DB2: Pagar cuota
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       EXEC SQL INCLUDE SQLCA END-EXEC.
       COPY ACNC002.
       COPY ACNC0112.
       LINKAGE SECTION.
       01 DFHCOMMAREA.
          COPY ACNC001.
       PROCEDURE DIVISION USING DFHCOMMAREA.
           MOVE CC-OK TO CX-RESULT.
           EXEC SQL
             UPDATE SYNTH.AP_LOAN SET
           OUTSTANDING=OUTSTANDING-:CX-AMOUNT, STATE=CASE WHEN
           OUTSTANDING=:CX-AMOUNT THEN 'C' ELSE 'A' END WHERE
           LOAN_ID=:CX-RELATED AND ACCOUNT_ID=:CX-ACCOUNT AND
           CURRENCY=:CX-CURRENCY AND STATE='A' AND
           OUTSTANDING>=:CX-AMOUNT
           END-EXEC.
           EVALUATE SQLCODE
             WHEN 0
               CONTINUE
             WHEN 100
               MOVE 'AC0010' TO CX-RESULT
               GOBACK
             WHEN -803
               MOVE 'AC0009' TO CX-RESULT
               GOBACK
             WHEN OTHER
               MOVE 'AC0007' TO CX-RESULT
               GOBACK
           END-EVALUATE.
      *No se cumplio el predicado de actualizacion atomica.
           IF SQLERRD(3) = ZERO
               MOVE 'AC0010' TO CX-RESULT
               GOBACK
           END-IF.
           EXEC SQL
             INSERT INTO SYNTH.AP_PAYMENT VALUES ( :CX-REF, :CX-RELATED,
           :CX-AMOUNT, CURRENT DATE)
           END-EXEC.
           EVALUATE SQLCODE
             WHEN 0
               CONTINUE
             WHEN 100
               MOVE 'AC0010' TO CX-RESULT
               GOBACK
             WHEN -803
               MOVE 'AC0009' TO CX-RESULT
               GOBACK
             WHEN OTHER
               MOVE 'AC0007' TO CX-RESULT
               GOBACK
           END-EVALUATE.
           GOBACK.
