       IDENTIFICATION DIVISION.
       PROGRAM-ID. AI2C1010.
      *Persistencia DB2: Validar cliente/KYC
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
             SELECT STATE, KYC_UNTIL INTO :CX-STATE, :CX-DATE FROM
           SYNTH.AI_CUSTOMER WHERE CUSTOMER_ID=:CX-CUSTOMER AND
           STATE='A' AND KYC_UNTIL>=CURRENT DATE
           END-EXEC.
           EVALUATE SQLCODE
             WHEN 0
               CONTINUE
             WHEN 100
               MOVE 'AI0001' TO CX-RESULT
               GOBACK
             WHEN -803
               MOVE 'AC0009' TO CX-RESULT
               GOBACK
             WHEN OTHER
               MOVE 'AC0007' TO CX-RESULT
               GOBACK
           END-EVALUATE.
           GOBACK.
