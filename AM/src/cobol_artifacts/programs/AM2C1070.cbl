       IDENTIFICATION DIVISION.
       PROGRAM-ID. AM2C1070.
      *Persistencia DB2: Anular autorización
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
             UPDATE SYNTH.AM_PURCHASE SET STATE='R' WHERE
           REF_ID=:CX-RELATED AND ACCOUNT_ID=:CX-ACCOUNT AND STATE='P'
           AND AMOUNT=:CX-AMOUNT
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
           GOBACK.
