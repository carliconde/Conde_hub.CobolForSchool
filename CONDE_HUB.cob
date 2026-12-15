
       >>SOURCE FORMAT FREE
IDENTIFICATION DIVISION.
PROGRAM-ID. GADGET-SHOP.

ENVIRONMENT DIVISION.

DATA DIVISION.
WORKING-STORAGE SECTION.

01 PRODUCT-TABLE.
   05 PRODUCT OCCURS 5 TIMES.
      10 PRODUCT-NAME PIC X(25).
      10 PRODUCT-PRICE PIC 9(6)V99.
      10 PRODUCT-STOCK PIC 999.
      10 PRODUCT-CART PIC 999.

01 CHOICE-TEXT PIC X(10).
01 QTY-TEXT PIC X(10).

01 CHOICE PIC 99.
01 QTY PIC 999.

01 I PIC 99.
01 TOTAL PIC 9(8)V99 VALUE 0.
01 SUBTOTAL PIC 9(8)V99 VALUE 0.

01 DISPLAY-PRICE PIC $ZZ,ZZ9.99.
01 DISPLAY-SUBTOTAL PIC $ZZ,ZZ9.99.
01 DISPLAY-TOTAL PIC $ZZ,ZZ9.99.

01 CONTINUE-SHOPPING PIC X VALUE 'Y'.

PROCEDURE DIVISION.

MAIN-PROGRAM.

    PERFORM INITIALIZE-PRODUCTS

    DISPLAY "===================================="
    DISPLAY "       WELCOME TO CONDE HUB"
    DISPLAY "   ONLINE ONE STOP GADGET SHOP"
    DISPLAY "===================================="

    PERFORM UNTIL CONTINUE-SHOPPING = 'N'

        PERFORM DISPLAY-PRODUCTS

        DISPLAY " "
        DISPLAY "Enter product number (0 to checkout): "
        ACCEPT CHOICE-TEXT

        IF FUNCTION TEST-NUMVAL(CHOICE-TEXT) = 0
            COMPUTE CHOICE = FUNCTION NUMVAL(CHOICE-TEXT)

            EVALUATE CHOICE
                WHEN 0
                    MOVE 'N' TO CONTINUE-SHOPPING

                WHEN 1 THRU 5
                    PERFORM ADD-TO-CART

                WHEN OTHER
                    DISPLAY "Invalid product number!"
            END-EVALUATE

        ELSE
            DISPLAY "Please enter a valid number!"
        END-IF

    END-PERFORM

    PERFORM CHECKOUT

    DISPLAY " "
    DISPLAY "Thank you for shopping at GADGET HUB!"
    DISPLAY "Have a great day!"

    STOP RUN.

INITIALIZE-PRODUCTS.

    MOVE "Smartphone" TO PRODUCT-NAME(1)
    MOVE 8999.00 TO PRODUCT-PRICE(1)
    MOVE 010 TO PRODUCT-STOCK(1)
    MOVE 0 TO PRODUCT-CART(1)

    MOVE "Laptop" TO PRODUCT-NAME(2)
    MOVE 35999.00 TO PRODUCT-PRICE(2)
    MOVE 005 TO PRODUCT-STOCK(2)
    MOVE 0 TO PRODUCT-CART(2)

    MOVE "Headphones" TO PRODUCT-NAME(3)
    MOVE 1499.00 TO PRODUCT-PRICE(3)
    MOVE 020 TO PRODUCT-STOCK(3)
    MOVE 0 TO PRODUCT-CART(3)

    MOVE "Smartwatch" TO PRODUCT-NAME(4)
    MOVE 2499.00 TO PRODUCT-PRICE(4)
    MOVE 015 TO PRODUCT-STOCK(4)
    MOVE 0 TO PRODUCT-CART(4)

    MOVE "Bluetooth Speaker" TO PRODUCT-NAME(5)
    MOVE 1899.00 TO PRODUCT-PRICE(5)
    MOVE 012 TO PRODUCT-STOCK(5)
    MOVE 0 TO PRODUCT-CART(5).

DISPLAY-PRODUCTS.

    DISPLAY " "
    DISPLAY "========== PRODUCT CATALOG =========="
    DISPLAY "NO.  PRODUCT              PRICE       STOCK"
    DISPLAY "------------------------------------------"

    PERFORM VARYING I FROM 1 BY 1 UNTIL I > 5

        MOVE PRODUCT-PRICE(I) TO DISPLAY-PRICE

        DISPLAY I "    "
            PRODUCT-NAME(I) " "
            DISPLAY-PRICE " "
            PRODUCT-STOCK(I)

    END-PERFORM

    DISPLAY "------------------------------------------".

ADD-TO-CART.

    DISPLAY " "
    DISPLAY "Selected: " PRODUCT-NAME(CHOICE)

    DISPLAY "Enter quantity: "
    ACCEPT QTY-TEXT

    IF FUNCTION TEST-NUMVAL(QTY-TEXT) = 0

        COMPUTE QTY = FUNCTION NUMVAL(QTY-TEXT)

        IF QTY > 0

            IF QTY <= PRODUCT-STOCK(CHOICE)

                ADD QTY TO PRODUCT-CART(CHOICE)
                SUBTRACT QTY FROM PRODUCT-STOCK(CHOICE)

                COMPUTE SUBTOTAL =
                    PRODUCT-PRICE(CHOICE) * QTY

                ADD SUBTOTAL TO TOTAL

                MOVE SUBTOTAL TO DISPLAY-SUBTOTAL

                DISPLAY " "
                DISPLAY "Product successfully added!"
                DISPLAY "Quantity: " QTY
                DISPLAY "Subtotal: " DISPLAY-SUBTOTAL

            ELSE
                DISPLAY "Not enough stock available!"
                DISPLAY "Available stock: "
                    PRODUCT-STOCK(CHOICE)
            END-IF

        ELSE
            DISPLAY "Quantity must be greater than zero!"
        END-IF

    ELSE
        DISPLAY "Invalid quantity!"
    END-IF.

CHECKOUT.

    DISPLAY " "
    DISPLAY "===================================="
    DISPLAY "           ORDER SUMMARY"
    DISPLAY "===================================="

    PERFORM VARYING I FROM 1 BY 1 UNTIL I > 5

        IF PRODUCT-CART(I) > 0

            COMPUTE SUBTOTAL =
                PRODUCT-PRICE(I) * PRODUCT-CART(I)

            MOVE SUBTOTAL TO DISPLAY-SUBTOTAL

            DISPLAY "Product: " PRODUCT-NAME(I)
            DISPLAY "Quantity: " PRODUCT-CART(I)
            DISPLAY "Subtotal: " DISPLAY-SUBTOTAL
            DISPLAY "--------------------------------"

        END-IF

    END-PERFORM

    MOVE TOTAL TO DISPLAY-TOTAL

    DISPLAY "TOTAL AMOUNT: " DISPLAY-TOTAL
    DISPLAY "===================================="

    IF TOTAL = 0
        DISPLAY "Your shopping cart is empty."
    ELSE
        DISPLAY "Order completed successfully!"
    END-IF.
