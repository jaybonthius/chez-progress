;;; Loading a library's object checks the files it included, and Chez finds
;;; an include only through source-directories: (ghostty) includes a file
;;; relative to its own repository, named by the first argument.
(source-directories (list "." (car (command-line-arguments))))
(load-program (cadr (command-line-arguments)))
