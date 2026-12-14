       IDENTIFICATION DIVISION.
       PROGRAM-ID. BA2C1020.
      *Persistencia DB2: Verificar asiento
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
             SELECT COUNT( *) , COALESCE( SUM( AMOUNT) , 0)  INTO
           :WS-COUNT, :CX-BALANCE FROM SYNTH.BA_ENTRY WHERE
           REF_ID=:CX-REF AND ACCOUNT_ID=:CX-ACCOUNT AND KIND=:CX-KIND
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
      *Asiento de dos piernas balanceado.
           IF WS-COUNT NOT = 2 OR CX-BALANCE NOT = 0
               MOVE 'BA0001' TO CX-RESULT
               GOBACK
           END-IF.
           GOBACK.
