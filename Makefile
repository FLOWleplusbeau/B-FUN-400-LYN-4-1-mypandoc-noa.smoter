##
## EPITECH PROJECT, 2025
## mypandoc
## File description:
## Makefile
##

TARGET = mypandoc

TEST_COVERAGE = test/coverage

all :
	@stack build --copy-bins

clean:
	@stack clean

fclean:
	@rm -rf ${TARGET}

tests_run:
	@stack test

re : fclean all

.PHONY: re run fclean clean all
