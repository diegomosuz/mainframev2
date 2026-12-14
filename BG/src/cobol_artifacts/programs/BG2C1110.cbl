       IDENTIFICATION DIVISION.
       PROGRAM-ID. BG2C1110.
      *Persistencia DB2: Baja lógica de cuenta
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
             UPDATE SYNTH.BG_ACCOUNT SET STATE='C', UPDATE_DATE=CURRENT
           DATE WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE IN ( 'A', 'B',
           'D')  AND BALANCE=0 AND HELD=0 AND NOT EXISTS ( SELECT 1 FROM
           SYNTH.AM_CARD WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE IN (
           'A', 'B') )  AND NOT EXISTS ( SELECT 1 FROM SYNTH.AP_LOAN
           WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE='A')
           END-EXEC.
           EVALUATE SQLCODE
             WHEN 0
               CONTINUE
             WHEN 100
               MOVE 'BG0003' TO CX-RESULT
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
               MOVE 'BG0003' TO CX-RESULT
               GOBACK
           END-IF.
           EXEC SQL
             UPDATE SYNTH.BG_OWNER SET STATE='I' WHERE
           ACCOUNT_ID=:CX-ACCOUNT AND STATE='A'
           END-EXEC.
           EVALUATE SQLCODE
             WHEN 0
               CONTINUE
             WHEN 100
               MOVE 'BG0003' TO CX-RESULT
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
               MOVE 'BG0003' TO CX-RESULT
               GOBACK
           END-IF.
           GOBACK.
