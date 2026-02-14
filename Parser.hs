module Parser (parseLambda, parseLine) where

import Control.Monad
import Control.Applicative

import Lambda
import Binding

newtype Parser a = Parser { parse :: String -> Maybe (a, String) }

instance Functor Parser where
    -- fmap aplică o funcție f peste rezultatul unui parser p
    fmap f p = Parser $ \s -> case parse p s of
        -- Dacă parserul p are succes și întoarce o valoare a și sufixul rest,
        -- aplic funcția f pe a și returnez noul rezultat cu același rest
        Just (a, rest) -> Just (f a, rest)
        -- Dacă p eșuează, întorc și eu eșec
        Nothing -> Nothing

instance Applicative Parser where
    -- pure creează un parser care nu consumă nimic și întoarce valoarea x
    pure x = Parser $ \s -> Just (x, s)
    -- <*> combină un parser care întoarce o funcție (pf)
    -- cu un parser care întoarce un argument (pa),
    -- și aplică funcția pe rezultat
    Parser pf <*> Parser pa = Parser $ \s -> do
        -- Mai întâi parsez folosind pf, obțin funcția `f` și restul `s1`
        (f, s1) <- pf s
        -- Apoi parsez restul șirului `s1` cu pa, obțin valoarea `a` și restul `s2`
        (a, s2) <- pa s1
        -- Aplic funcția `f` pe argumentul `a` și întorc rezultatul și restul `s2`
        return (f a, s2)

instance Monad Parser where
    -- Operatorul >>= (bind) leagă un parser p de o funcție f
    -- care construiește un nou parser pe baza valorii obținute din p
    p >>= f = Parser $ \s -> do
        -- Mai întâi rulez parserul p pe inputul s,
        -- obțin o valoare a și restul inputului rest
        (a, rest) <- parse p s
        -- Apoi aplic funcția f pe valoarea a, rezultând un nou parser,
        -- pe care îl rulez pe restul inputului
        parse (f a) rest

instance Alternative Parser where
    -- empty este un parser care eșuează întotdeauna,
    -- adică nu produce niciun rezultat indiferent de input
    empty = Parser $ const Nothing
    -- <|> încearcă mai întâi parserul p1.
    -- Dacă p1 reușește, întorc rezultatul lui.
    -- Dacă p1 eșuează, încerc parserul p2 pe același input s
    p1 <|> p2 = Parser $ \s -> parse p1 s <|> parse p2 s

-- Creez un parser care acceptă doar un caracter
charParser :: Char -> Parser Char
charParser c = Parser $ \s -> case s of
    -- Dacă șirul nu e gol și primul caracter e exact c,
    -- întorc acel caracter și restul șirului
    (x:xs) | x == c -> Just (x, xs)
    _ -> Nothing

-- Creez un parser care acceptă orice caracter ce satisface predicatul p
predicateParser :: (Char -> Bool) -> Parser Char
predicateParser p = Parser $ \s -> case s of
    -- Dacă șirul nu e gol și primul caracter x satisface predicatul p,
    -- întorc caracterul x și restul șirului xs
    (x:xs) | p x -> Just (x, xs)
    _ -> Nothing

-- Creez un parser care consumă zero sau mai multe spații
-- și nu returnează nimic relevant (doar ())
whitespace :: Parser ()
whitespace = do
    -- Aplic parserul charParser ' ' de zero sau mai multe ori
    -- Ignor rezultatul (lista de spații)
    many (charParser ' ')
    -- Returnez valoarea unitate () pentru a semnala succesul fără conținut
    return ()

-- Verific dacă un caracter este o literă mică din alfabetul englez
isLowerChar :: Char -> Bool
isLowerChar c = c `elem` (['a'..'z'])

-- Verific dacă un caracter este fie o literă mare, fie o cifră
isUpperOrDigitChar :: Char -> Bool
isUpperOrDigitChar c = c `elem` (['A'..'Z'] ++ ['0'..'9'])

-- Parsez un nume de variabilă format doar din litere mici
lowerName :: Parser String
lowerName = do
    -- Citesc prima literă, care trebuie să fie o literă mică
    c <- predicateParser isLowerChar
    -- Citesc zero sau mai multe litere mici după prima
    cs <- many (predicateParser isLowerChar)
    -- Concatenez toate caracterele într-un singur string și îl returnez
    return (c:cs)

-- Parsez un nume de macro format din litere mari și/sau cifre
upperName :: Parser String
upperName = some (predicateParser isUpperOrDigitChar)

-- Parsez o variabilă și o transform într-o expresie lambda de tip Var
varExpr :: Parser Lambda
varExpr = do
    -- Parsez un nume de variabilă
    name <- lowerName
    -- Întorc constructorul Var aplicat pe acel nume
    return (Var name)

-- Parsez un macro și îl transform într-o expresie lambda de tip Macro
macroExpr :: Parser Lambda
macroExpr = do
    -- Parsez un nume de macro
    name <- upperName
    -- Întorc constructorul Macro aplicat pe acel nume
    return (Macro name)

-- Parsez o abstracție lambda
absExpr :: Parser Lambda
absExpr = do
    -- Caut caracterul '\' care marchează începutul unei abstracții
    charParser '\\'
    -- Ignor orice spații care pot urma
    whitespace
    -- Parsez numele variabilei legate (obligatoriu literă mică)
    name <- lowerName
    -- Ignor din nou spații, în cazul în care sunt înainte de '.'
    whitespace
    -- Caut caracterul '.' care separă parametrul de corpul expresiei
    charParser '.'
    -- Ignor eventualele spații dintre '.' și corp
    whitespace
    -- Parsez corpul expresiei lambda recursiv
    body <- lambdaExprP
    -- Construiesc nodul de tip Abs cu numele variabilei și corpul obținut
    return (Abs name body)

-- Parsez o aplicație lambda
appExpr :: Parser Lambda
appExpr = do
    -- Caut paranteza de deschidere '('
    charParser '('
    -- Ignor eventualele spații după '('
    whitespace
    -- Parsez prima expresie (funcția aplicată)
    f <- lambdaExprP
    -- Ignor eventuale spații între cele două expresii
    whitespace
    -- Parsez a doua expresie (argumentul funcției)
    a <- lambdaExprP
    -- Ignor spațiile de dinaintea parantezei de închidere
    whitespace
    -- Caut paranteza de închidere ')'
    charParser ')'
    -- Construiesc o aplicație cu f și a
    return (App f a)

-- Parsez o expresie lambda generică:
-- poate fi o abstracție, o aplicație, un macro sau o variabilă
lambdaExprP :: Parser Lambda
lambdaExprP = absExpr <|> appExpr <|> macroExpr <|> varExpr

-- 2.1. / 3.2.
-- Transform un șir de caractere într-o expresie Lambda
parseLambda :: String -> Lambda
parseLambda s = case parse lambdaExprP s of
    -- Dacă parsarea reușește și nu mai rămâne text neparsat,
    -- returnez expresia Lambda rezultată
    Just (l, "") -> l

-- 3.3.
-- Parsez o linie de cod: fie o legare de macro (nume = expresie), fie o evaluare
parseLine :: String -> Either String Line
parseLine s = case break (== '=') s of
    -- Dacă linia conține un '=', încerc să parsez o legătură (Binding)
    (name, '=':rest) -> case parse lambdaExprP rest of
        Just (l, "") -> Right (Binding name l)  -- Parsarea a reușit: creez Binding-ul
        _ -> Left "eroare"  -- Parsarea a eșuat: returnez o eroare
    -- Dacă nu am un '=', tratez linia ca o expresie de evaluat
    _ ->
        case parse lambdaExprP s of
            Just (l, "") -> Right (Eval l)  -- Parsarea a reușit: returnez Eval
            _ -> Left "eroare"  -- Parsarea a eșuat: returnez o eroare
