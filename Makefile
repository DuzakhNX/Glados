##
## EPITECH PROJECT, 2024
## GlaDos_Mirror
## File description:
## Makefile
##

BIN_NAME			= glados
STACK_NAME	= GlaDos

all: $(BIN_NAME)

$(BIN_NAME):
	stack build
	cp $$(stack path --local-install-root)/bin/$(STACK_NAME)-exe ./$(BIN_NAME)

clean:
	stack clean

fclean:
	stack purge
	rm ./$(BIN_NAME) -f
	rm -rf ./src/LISP/*.hi ./src/LISP/*.o
	rm -rf ./src/LISP/Evaluation/*.hi ./src/LISP/Evaluation/*.o
	rm -rf ./app/*.hi ./app/*.o

re: fclean all

tests_run:
	stack test --coverage