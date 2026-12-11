       >>SOURCE FORMAT FREE
IDENTIFICATION DIVISION.
PROGRAM-ID. CASA-ITALIA.

ENVIRONMENT DIVISION.

DATA DIVISION.
WORKING-STORAGE SECTION.

01 MENU-TABLE.
   05 MENU-ITEM OCCURS 8 TIMES.
      10 ITEM-NAME  PIC X(25).
      10 ITEM-PRICE PIC 9(4)V99.
      10 ITEM-STOCK PIC 999.
      10 CART-QTY   PIC 999.

01 WS-CHOICE          PIC 9 VALUE 9.
01 WS-QUANTITY        PIC 999.
01 WS-IDX             PIC 9.
01 WS-MENU-NUM        PIC 9.
01 WS-PRICE-EDIT      PIC Z,ZZ9.99.
01 WS-AMOUNT-EDIT     PIC Z,ZZZ,ZZ9.99.
01 WS-LINE-AMOUNT     PIC 9(7)V99.
01 WS-TOTAL           PIC 9(7)V99 VALUE 0.
01 WS-QUANTITY-EDIT   PIC ZZ9.
01 WS-ORDER-COUNT     PIC 999 VALUE 0.

PROCEDURE DIVISION.

MAIN-PROCEDURE.
    PERFORM INITIALIZE-MENU

    DISPLAY "=============================================="
    DISPLAY "             CASA ITALIA"
    DISPLAY "          ITALIAN CUISINE STORE"
    DISPLAY "=============================================="

    PERFORM UNTIL WS-CHOICE = 0
        PERFORM DISPLAY-MENU

        DISPLAY " "
        DISPLAY "Enter item number to order."
        DISPLAY "Enter 0 to proceed to checkout."
        DISPLAY "Your choice: " WITH NO ADVANCING
        ACCEPT WS-CHOICE

        IF WS-CHOICE >= 1 AND WS-CHOICE <= 8
            PERFORM PROCESS-ORDER
        ELSE
            IF WS-CHOICE NOT = 0
                DISPLAY "Invalid choice. Please select 1 to 8, or 0."
            END-IF
        END-IF
    END-PERFORM

    PERFORM DISPLAY-RECEIPT
    STOP RUN.

INITIALIZE-MENU.
    MOVE "Margherita Pizza"       TO ITEM-NAME(1)
    MOVE 299.00                   TO ITEM-PRICE(1)
    MOVE 020                      TO ITEM-STOCK(1)
    MOVE 0                        TO CART-QTY(1)

    MOVE "Pepperoni Pizza"        TO ITEM-NAME(2)
    MOVE 349.00                   TO ITEM-PRICE(2)
    MOVE 015                      TO ITEM-STOCK(2)
    MOVE 0                        TO CART-QTY(2)

    MOVE "Spaghetti Carbonara"    TO ITEM-NAME(3)
    MOVE 259.00                   TO ITEM-PRICE(3)
    MOVE 020                      TO ITEM-STOCK(3)
    MOVE 0                        TO CART-QTY(3)

    MOVE "Lasagna"                TO ITEM-NAME(4)
    MOVE 289.00                   TO ITEM-PRICE(4)
    MOVE 015                      TO ITEM-STOCK(4)
    MOVE 0                        TO CART-QTY(4)

    MOVE "Fettuccine Alfredo"     TO ITEM-NAME(5)
    MOVE 275.00                   TO ITEM-PRICE(5)
    MOVE 018                      TO ITEM-STOCK(5)
    MOVE 0                        TO CART-QTY(5)

    MOVE "Chicken Parmigiana"     TO ITEM-NAME(6)
    MOVE 325.00                   TO ITEM-PRICE(6)
    MOVE 012                      TO ITEM-STOCK(6)
    MOVE 0                        TO CART-QTY(6)

    MOVE "Tiramisu"               TO ITEM-NAME(7)
    MOVE 159.00                   TO ITEM-PRICE(7)
    MOVE 025                      TO ITEM-STOCK(7)
    MOVE 0                        TO CART-QTY(7)

    MOVE "Italian Iced Coffee"    TO ITEM-NAME(8)
    MOVE 120.00                   TO ITEM-PRICE(8)
    MOVE 030                      TO ITEM-STOCK(8)
    MOVE 0                        TO CART-QTY(8).

DISPLAY-MENU.
    DISPLAY " "
    DISPLAY "--------------- ITALIAN MENU ----------------"
    DISPLAY "NO.  FOOD ITEM                 PRICE     STOCK"
    DISPLAY "----------------------------------------------"

    PERFORM VARYING WS-IDX FROM 1 BY 1 UNTIL WS-IDX > 8
        MOVE WS-IDX TO WS-MENU-NUM
        MOVE ITEM-PRICE(WS-IDX) TO WS-PRICE-EDIT
        MOVE ITEM-STOCK(WS-IDX) TO WS-QUANTITY-EDIT

        DISPLAY WS-MENU-NUM "    "
                ITEM-NAME(WS-IDX) " "
                WS-PRICE-EDIT "    "
                WS-QUANTITY-EDIT
    END-PERFORM

    DISPLAY "----------------------------------------------".

PROCESS-ORDER.
    DISPLAY "Selected: " ITEM-NAME(WS-CHOICE)
    DISPLAY "Enter quantity: " WITH NO ADVANCING
    ACCEPT WS-QUANTITY

    IF WS-QUANTITY <= 0
        DISPLAY "Quantity must be greater than zero."
    ELSE
        IF WS-QUANTITY > ITEM-STOCK(WS-CHOICE)
            DISPLAY "Sorry, not enough stock available."
            DISPLAY "Available quantity: " ITEM-STOCK(WS-CHOICE)
        ELSE
            ADD WS-QUANTITY TO CART-QTY(WS-CHOICE)
            SUBTRACT WS-QUANTITY FROM ITEM-STOCK(WS-CHOICE)
            ADD 1 TO WS-ORDER-COUNT

            DISPLAY "Item successfully added to your order!"
            DISPLAY "Quantity added: " WS-QUANTITY
        END-IF
    END-IF.

DISPLAY-RECEIPT.
    DISPLAY " "
    DISPLAY "=============================================="
    DISPLAY "             CASA ITALIA"
    DISPLAY "              ORDER RECEIPT"
    DISPLAY "=============================================="
    DISPLAY "FOOD ITEM                  QTY       AMOUNT"
    DISPLAY "----------------------------------------------"

    MOVE 0 TO WS-TOTAL

    PERFORM VARYING WS-IDX FROM 1 BY 1 UNTIL WS-IDX > 8
        IF CART-QTY(WS-IDX) > 0
            COMPUTE WS-LINE-AMOUNT =
                ITEM-PRICE(WS-IDX) * CART-QTY(WS-IDX)
            ADD WS-LINE-AMOUNT TO WS-TOTAL

            MOVE WS-LINE-AMOUNT TO WS-AMOUNT-EDIT
            MOVE CART-QTY(WS-IDX) TO WS-QUANTITY-EDIT

            DISPLAY ITEM-NAME(WS-IDX) " "
                    WS-QUANTITY-EDIT "    "
                    WS-AMOUNT-EDIT
        END-IF
    END-PERFORM

    DISPLAY "----------------------------------------------"
    MOVE WS-TOTAL TO WS-AMOUNT-EDIT
    DISPLAY "TOTAL AMOUNT:                 PHP " WS-AMOUNT-EDIT
    DISPLAY "=============================================="

    IF WS-ORDER-COUNT = 0
        DISPLAY "No items were ordered."
    ELSE
        DISPLAY "Thank you for ordering at Casa Italia!"
        DISPLAY "Enjoy your Italian meal!"
    END-IF

    DISPLAY "==============================================".
