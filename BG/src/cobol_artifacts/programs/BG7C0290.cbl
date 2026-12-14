       IDENTIFICATION DIVISION.
       PROGRAM-ID. BG7C0290.
      *Validaciones de entrada: Consultar diferencia de conciliación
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
      *ACCOUNT obligatorio.
           IF CX-ACCOUNT = SPACES
               MOVE 'AC0003' TO CX-RESULT
               GOBACK
           END-IF.
      *BRANCH obligatorio.
           IF CX-BRANCH = SPACES
               MOVE 'AC0003' TO CX-RESULT
               GOBACK
           END-IF.
      *DATE obligatorio.
           IF CX-DATE = SPACES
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
           GOBACK.
