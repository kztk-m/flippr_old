SRC = TDParser.hs WadlerPpr.hs Syntax.hs CodeGen.hs Main.hs 
TARGET = invppr 


all : $(TARGET)

$(TARGET): Parser.hs Lexer.hs $(SRC)
	ghc -o $(TARGET) --make Main

Parser.hs : Parser.y
	happy -gca Parser.y

Lexer.hs : Lexer.x 
	alex Lexer.x 

clean:
	rm -f *.hi
	rm -f *.o 
	rm -f *.prof
	rm -f $(TARGET)
	rm -f Lexer.hs
	rm -f Parser.hs 
