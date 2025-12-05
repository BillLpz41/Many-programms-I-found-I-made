import System.IO

ahorcado :: IO ()
ahorcado = do 
            putStrLn "Piensa en una palabra:"
            palabra <- sgetLine
            putStrLn "Quieres jugar en facil o dificil? Di 'fa'para facil o 'di' para dificil (si fallas al escribirlo, lo pondre en dificil eh!)"
            dif <- getLine
            let nivel = dificultad dif
            putStrLn "Trata de adivinar la palabra:"
            putStrLn "NOTA: SI ADIVINAS UNA LETRA, DEBES PONERLA EN TUS SIGUIENTES INTENTOS SI QUIERES GANAR. TU CANTIDAD DE INTENTOS ES LA CANTIDAD DE LETRAS DE LA PALABRA (solo en facil)." 
            play palabra (longitud palabra nivel)

sgetLine :: IO String
sgetLine = do x <- getCh
              if x == '\n' then
                 do putChar x
                    return []
              else
                 do putChar '-'
                    xs <- sgetLine
                    return (x:xs)

getCh :: IO Char
getCh = do hSetEcho stdin False
           x <- getChar
           hSetEcho stdin True
           return x

play :: String -> Int -> IO ()
play palabra intentos = do 
                 putStrLn "?"
                 adivinar <- getLine
                 if intentos >=1 then
                   if adivinar == palabra then
                    putStrLn "Conseguido!!"
                   else
                    do putStrLn (match palabra adivinar intentos)
                       putStrLn "Te quedan"
                       print (restante intentos)
                       putStrLn "intentos"
                       let intentos1 = (restante intentos) 
                       play palabra intentos1
                 else
                    do putStrLn "OH! Perdiste :("
                       putStrLn "Te han ahorcado!"
                       putStrLn "¿Quieres jugar otra vez? ¿'si' o 'no'?"
                       respuesta <- getLine
                       if respuesta == "si" then
                          ahorcado
                       else if respuesta == "no" then
                          putStrLn "Pues adios..."
                       else do putStrLn "No dijiste 'si' o 'no'!"

match :: String -> (String -> (Int -> String))
match xs ys c = [if elem x ys then x else '-' | x <- xs]

longitud :: String -> (Int -> Int)
longitud palabra level = (length palabra) `div` level

restante :: Int -> Int
restante c = ((\x -> (x-1)) c)

dificultad :: String -> Int
dificultad resp = if resp == "fa" then
                    1
                  else
                    2
                  