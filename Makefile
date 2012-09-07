SRC = $(shell find . -name \*.hs)
TARGET = FliPpr 


all : $(TARGET)

$(TARGET): Parser.hs Lexer.hs $(SRC)
	ghc -o $(TARGET) --make Main +RTS -H 

Parser.hs : Parser.y
	happy -gca Parser.y -ipout.txt

Lexer.hs : Lexer.x 
	alex Lexer.x 

Memo.html : Memo
	pandoc -c memo.css -s Memo > Memo.html 

clean:
	rm -f *.hi
	rm -f *.o 
	rm -f *.prof
	rm -f $(TARGET)
	rm -f Lexer.hs
	rm -f Parser.hs 
	rm -f Memo.html
	rm -f pout.txt
