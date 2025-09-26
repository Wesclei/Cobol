      *    ------------------------------------------------------------  
      *                   CAIXA ELETRÔNICO
      *    ------------------------------------------------------------  
        IDENTIFICATION DIVISION.
            PROGRAM-ID. CEP010.
            AUTHOR "Wesclei Araujo".
        DATA DIVISION.
        WORKING-STORAGE SECTION.
        77 WS-OPCAO PIC X(2).
        77 WS-SALDO PIC 9(10)V99 VALUE ZERO.
        77 WS-DEPOSITO PIC 9(10)V99 VALUE ZERO.
        77 WS-SAQUE PIC 9(10)V99 VALUE ZERO.
        PROCEDURE DIVISION.
        P001-MENU1.
                DISPLAY "--------------------------------------".
                DISPLAY "-           BANCO VERDE              -".
                DISPLAY "1 - DEPÓSITO".
                DISPLAY "2 - SAQUE".
                DISPLAY "3 - CONSULTAR SALDO".
                DISPLAY "4 - SAIR".
                ACCEPT WS-OPCAO.

            EVALUATE WS-OPCAO
                WHEN '1'
                    DISPLAY "--------------------------------------"
                    DISPLAY "-           BANCO VERDE              -"
                    DISPLAY "DIGITE O VALOR DO DEPÓSITO"
                    ACCEPT WS-DEPOSITO
                    COMPUTE WS-SALDO = WS-SALDO + WS-DEPOSITO
                    DISPLAY "DEPÓSITO EFETIVADO"
                    PERFORM P001-MENU1 
                WHEN '2'
                    DISPLAY "--------------------------------------"
                    DISPLAY "-           BANCO VERDE              -"
                    DISPLAY "DIGITE O VALOR DO SAQUE"
                    ACCEPT WS-SAQUE
                    IF WS-SAQUE > WS-SALDO
                    THEN
                        DISPLAY "SALDO INSUFICIENTE PARA A OPERAÇÃO"
                    ELSE 
                        COMPUTE WS-SALDO = WS-SALDO - WS-SAQUE
                        DISPLAY "SAQUE REALIZADO COM SUCESSO"
                    END-IF
                    PERFORM P001-MENU1
                WHEN '3'
                    DISPLAY "--------------------------------------"
                    DISPLAY "-           BANCO VERDE              -"
                    DISPLAY "O SALDO DISPONÍVEL É DE: " WS-SALDO
                    PERFORM P001-MENU1
                WHEN '4'
                    DISPLAY "OBRIGADO POR UTILIZAR NOSSO SISTEMA"
                    CONTINUE
                WHEN OTHER
                    PERFORM P001-MENU1
           END-EVALUATE.       
           STOP RUN.      
        END PROGRAM CEP010.
