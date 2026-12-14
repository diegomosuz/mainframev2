       IDENTIFICATION DIVISION.
       PROGRAM-ID. AL7C0010.
      *Validaciones de entrada: Evaluar restricción
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY ACNC002.
       LINKAGE SECTION.
       01 DFHCOMMAREA.
          COPY ACNC001.
       PROCEDURE DIVISION USING DFHCOMMAREA.
           MOVE CC-OK TO CX-RESULT.
      *Version del contrato V01.
           IF CX-VERSION NOT = CC-VERSION
               MOVE 'AC0002' TO CX-RESULT
               GOBACK
           END-IF.
      *BRANCH obligatorio.
           IF CX-BRANCH = SPACES
               MOVE 'AC0003' TO CX-RESULT
               GOBACK
           END-IF.
      *CUSTOMER obligatorio.
           IF CX-CUSTOMER = SPACES
               MOVE 'AC0003' TO CX-RESULT
               GOBACK
           END-IF.
      *OP obligatorio.
           IF CX-OP = SPACES
               MOVE 'AC0003' TO CX-RESULT
               GOBACK
           END-IF.
      *USER obligatorio.
           IF CX-USER = SPACES
               MOVE 'AC0003' TO CX-RESULT
               GOBACK
           END-IF.
      *Umbral AML sintético de un millón por operación.
           IF CX-AMOUNT > 1000000
               MOVE 'AL0002' TO CX-RESULT
               GOBACK
           END-IF.
           GOBACK.
