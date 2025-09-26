        IDENTIFICATION DIVISION.
        PROGRAM-ID JUROS.

        ENVIRONMENT DIVISION.
        CONFIGURATION SECTION.
        SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
           CURRENCY SIGN IS 'R$' WITH PICTURE SYMBOL '$'.

        DATA DIVISION.
        WORKING-STORAGE SECTION.
        77 WS-VALOR-PRINCIPAL    PIC $9(5),99.
        77 WS-TAXA-JUROS         PIC 99,999.
        77 WS-PERIODO            PIC 999.
        77 WS-JUROS-SIMPLES      PIC $9(5),99.
        77 WS-MONTANTE-SIMPLES   PIC $9(5),99.
        77 WS-JUROS-COMPOSTOS    PIC $9(5),99.
        77 WS-MONTANTE-COMPOSTO  PIC $9(5),99.

        77 WS-VP-NUM             PIC 9(5)V99.
        77 WS-TJ-NUM             PIC 9(3)V999.
        77 WS-PERIODO-NUM        PIC 999.
        77 WS-JS-NUM             PIC 9(5)V99.
        77 WS-MS-NUM             PIC 9(5)V99.
        77 WS-JC-NUM             PIC 9(5)V99.
        77 WS-MC-NUM             PIC 9(5)V99.

        77 WS-RESPOSTA           PIC X(1).

        PROCEDURE DIVISION.
        INICIO.

           DISPLAY "===========================================".
           DISPLAY "*  CALCULO DE JUROS - SIMPLES E COMPOSTO  *".
           DISPLAY " ".
      *ENTRADA DE DADOS
           DISPLAY "Informe o valor principal (R$): " 
                                                   WITH NO ADVANCING.
           ACCEPT WS-VALOR-PRINCIPAL.
           MOVE WS-VALOR-PRINCIPAL TO WS-VP-NUM.

           DISPLAY "Informe a taxa de juros (% ao mes): "    
                                                    WITH NO ADVANCING.
           ACCEPT WS-TAXA-JUROS.
           MOVE WS-TAXA-JUROS TO WS-TJ-NUM.
           
           DISPLAY "Informe o periodo (meses): " WITH NO ADVANCING.
           ACCEPT WS-PERIODO.
           MOVE WS-PERIODO TO WS-PERIODO-NUM.
      
      *CALCULO DE JUROS SIMPLES
        COMPUTE WS-JS-NUM = 
                   WS-VP-NUM * (WS-TJ-NUM / 100) * WS-PERIODO-NUM.
      *MONTANTE SIMPLES
        COMPUTE WS-MS-NUM = WS-VP-NUM + WS-JS-NUM.

        MOVE WS-JS-NUM TO WS-JUROS-SIMPLES.
        MOVE WS-MS-NUM TO WS-MONTANTE-SIMPLES.

      *CALCULO DE JUROS COMPOSTOS
        COMPUTE WS-MC-NUM = WS-VP-NUM *
                   (1 + (WS-TJ-NUM / 100)) ** WS-PERIODO-NUM.
      *MONTANTE COMPOSTO
        COMPUTE WS-JC-NUM = WS-MC-NUM - WS-VP-NUM.

        MOVE WS-JC-NUM TO WS-JUROS-COMPOSTOS.
        MOVE WS-MC-NUM TO WS-MONTANTE-COMPOSTO.
      
      *EXIBIR RESULTAODS.
        DISPLAY " ".
        DISPLAY "*                RESULTADOS               *".
        DISPLAY "===========================================".
        DISPLAY "*              JUROS SIMPLES              *".
        DISPLAY "===========================================".
        DISPLAY "JUROS: R" FUNCTION TRIM(WS-JUROS-SIMPLES).
        DISPLAY "MONTANTE: R" FUNCTION TRIM(WS-MONTANTE-SIMPLES).
        DISPLAY "===========================================".
        DISPLAY "*            JUROS COMPOSTOS              *".
        DISPLAY "===========================================".
        DISPLAY "JUROS: R" FUNCTION TRIM(WS-JUROS-COMPOSTOS).
        DISPLAY "MONTANTE: R" FUNCTION TRIM(WS-MONTANTE-COMPOSTO).
        DISPLAY " ".
        DISPLAY "DESEJA REALIZAR UM NOVO CALCULO: " WITH NO ADVANCING.
        ACCEPT WS-RESPOSTA.

        IF WS-RESPOSTA = "S" OR "s"
           GO TO INICIO
        ELSE 
           DISPLAY " ".
           DISPLAY "Obrigado por utilizar nosso sistema :)".
           STOP RUN.