all:
	./Setup.lhs clean
	./Setup.lhs configure --prefix=.
	./Setup.lhs build
	./Setup.lhs install