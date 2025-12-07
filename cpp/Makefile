all: calc

calc: parser.tab.c lex.yy.c
	g++ -o calc parser.tab.c lex.yy.c -std=c++17

parser.tab.c parser.tab.h: parser.y
	bison -d parser.y

lex.yy.c: lexer.l parser.tab.h
	flex lexer.l

clean:
	rm -f calc parser.tab.c parser.tab.h lex.yy.c