module TestScanner where


import Scanner.Scanner


-- Unit tests


-- Integration tests
testBasicProgram :: IO()
testBasicProgram = do

    source <- readFile "tests/scanner/programs/basic.bminor"
    let (tokens, errors) = scan source

    print tokens
    print errors