       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BP3C0010.                                            00000020
      *===============================================================  00000030
      *Validacion secuencial de fichero OPS batch                       00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       INPUT-OUTPUT SECTION.                                            00000090
       FILE-CONTROL.                                                    00000100
           SELECT OPSIN ASSIGN TO OPSIN                                 00000110
             ORGANIZATION IS SEQUENTIAL.                                00000120
           SELECT OPSOUT ASSIGN TO OPSOUT                               00000130
             ORGANIZATION IS SEQUENTIAL.                                00000140
           SELECT ERRFILE ASSIGN TO ERRFILE                             00000150
             ORGANIZATION IS SEQUENTIAL.                                00000160
       DATA DIVISION.                                                   00000170
       FILE SECTION.                                                    00000180
       FD OPSIN RECORDING MODE F.                                       00000190
       01 OPS-IN-REC.                                                   00000200
          COPY BGNCOP01.                                                00000210
       FD OPSOUT RECORDING MODE F.                                      00000220
       01 OPS-OUT-REC PIC X(128).                                       00000230
       FD ERRFILE RECORDING MODE F.                                     00000240
       01 ERR-REC PIC X(128).                                           00000250
       WORKING-STORAGE SECTION.                                         00000260
       01 WS-END PIC X VALUE SPACE.                                     00000270
       PROCEDURE DIVISION.                                              00000280
           MOVE ZERO TO RETURN-CODE                                     00000290
           OPEN INPUT OPSIN OUTPUT OPSOUT ERRFILE                       00000300
           PERFORM UNTIL WS-END = 'S'                                   00000310
               READ OPSIN AT END MOVE 'S' TO WS-END                     00000320
               NOT AT END PERFORM 1000-VALIDA END-READ                  00000330
           END-PERFORM                                                  00000340
           CLOSE OPSIN OPSOUT ERRFILE.                                  00000350
           GOBACK.                                                      00000360
       1000-VALIDA.                                                     00000370
           IF FR-REF = SPACES OR FR-ACCOUNT = SPACES                    00000380
               OR FR-TARGET = SPACES OR FR-AMOUNT = ZERO                00000390
               OR FR-CODE NOT = 'TRASPA'                                00000400
               WRITE ERR-REC FROM OPS-IN-REC                            00000410
               MOVE 4 TO RETURN-CODE                                    00000420
           ELSE                                                         00000430
               WRITE OPS-OUT-REC FROM OPS-IN-REC                        00000440
           END-IF.                                                      00000450
