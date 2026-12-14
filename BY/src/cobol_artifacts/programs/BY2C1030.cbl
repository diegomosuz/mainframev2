       IDENTIFICATION DIVISION.
       PROGRAM-ID. BY2C1030.
      *Persistencia DB2: Consultar transferencia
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
             SELECT ACCOUNT_ID, TARGET_ID, CURRENCY, AMOUNT, STATE INTO
           :CX-ACCOUNT, :CX-TARGET, :CX-CURRENCY, :CX-AMOUNT, :CX-STATE
           FROM SYNTH.BY_TRANSFER WHERE REF_ID=:CX-REF
           END-EXEC.
           EVALUATE SQLCODE
             WHEN 0
               CONTINUE
             WHEN 100
               MOVE 'AC0008' TO CX-RESULT
               GOBACK
             WHEN -803
               MOVE 'AC0009' TO CX-RESULT
               GOBACK
             WHEN OTHER
               MOVE 'AC0007' TO CX-RESULT
               GOBACK
           END-EVALUATE.
           GOBACK.
