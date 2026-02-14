module Lambda where

import Data.List (nub, (\\))

data Lambda = Var String
            | App Lambda Lambda
            | Abs String Lambda
            | Macro String

instance Show Lambda where
    show (Var x) = x
    show (App e1 e2) = "(" ++ show e1 ++ " " ++ show e2 ++ ")"
    show (Abs x e) = "λ" ++ x ++ "." ++ show e
    show (Macro x) = x

instance Eq Lambda where
    e1 == e2 = eq e1 e2 ([],[],[])
      where
        eq (Var x) (Var y) (env,xb,yb) = elem (x,y) env || (not $ elem x xb || elem y yb)
        eq (App e1 e2) (App f1 f2) env = eq e1 f1 env && eq e2 f2 env
        eq (Abs x e) (Abs y f) (env,xb,yb) = eq e f ((x,y):env,x:xb,y:yb)
        eq (Macro x) (Macro y) _ = x == y
        eq _ _ _ = False

-- 1.1.
-- Returnează o listă cu toate variabilele
vars :: Lambda -> [String]
vars l = case l of
    Var x -> [x]  -- O variabilă simplă
    App e1 e2 -> nub $ vars e1 ++ vars e2  -- Concatenează variabilele din aplicație
    Abs x e -> nub $ x : vars e  -- Adaugă variabila legată în listă

-- 1.2.
-- Returnează o listă cu toate variabilele libere
freeVars :: Lambda -> [String]
freeVars l = case l of
    -- Dacă expresia este o variabilă, atunci ea este liberă
    Var x -> [x]
    -- Dacă expresia este o aplicație (e1 e2),
    -- combin variabilele libere din ambele sub-expresii și elimin duplicatele
    App e1 e2 -> nub $ freeVars e1 ++ freeVars e2
    -- Dacă expresia este o abstracție,
    -- atunci x devine legată, deci o elimin din lista variabilelor libere ale corpului
    Abs x e -> filter (/= x) $ freeVars e

-- 1.3.
-- Generează prima variabilă care nu este în lista dată
newVar :: [String] -> String
newVar xs = head $ filter (`notElem` xs) candidates
-- Aleg primul șir de caractere (variabilă) din lista generată care NU este deja în xs
  where
    -- Încep să generez variabile de lungime 1, apoi 2, apoi 3, etc.
    candidates = gen 1
    -- Generez toate variabilele de lungime n, apoi continui recursiv cu lungime mai mare
    gen n = genN n ++ gen (n + 1)
    -- Pentru n = 1, generez toate variabilele formate dintr-o singură literă: "a", "b", ..., "z"
    genN 1 = [[c] | c <- ['a'..'z']]
    -- Pentru n > 1, generez toate combinațiile de litere de lungime n (ex: "aa", "ab", ..., "zz")
    genN n = [c : s | c <- ['a'..'z'], s <- genN (n - 1)]


-- 1.4.
-- Verifică dacă o expresie lambda este în formă normală
-- Adică nu mai conține niciun redex
isNormalForm :: Lambda -> Bool
isNormalForm l = case l of
    -- Dacă am o variabilă, este deja în formă normală
    Var _ -> True
    -- Dacă am un macro, îl consider în formă normală
    Macro _ -> True
    -- Dacă am o abstracție, verific recursiv dacă body este în formă normală
    Abs _ body -> isNormalForm body
    -- Dacă am o aplicație unde funcția este o abstracție, este un redex => nu e formă normală
    App (Abs _ _) _ -> False
    -- Dacă am o aplicație obișnuită (f a), verific recursiv dacă ambele părți sunt normale
    App e1 e2 -> isNormalForm e1 && isNormalForm e2

    
-- 1.5.
-- Înlocuiește toate aparițiile variabilei x din e1 cu e2
reduce :: String -> Lambda -> Lambda -> Lambda
reduce x e1 e2 = case e1 of
    -- Dacă am o variabilă
    Var y
        | x == y -> e2  -- Dacă variabila este chiar x, o înlocuiesc cu e2
        | otherwise -> Var y -- Dacă nu e x, o păstrez neschimbată
    -- Dacă am o aplicație (a b), reduc recursiv ambele componente
    App a b -> App (reduce x a e2) (reduce x b e2)
    -- Dacă am o abstracție
    Abs y body
        | x == y -> Abs y body  -- Dacă y e exact variabila x, nu o înlocuiesc (e deja legată)
        | y `elem` freeVars e2 ->  -- Dacă y apare liber în e2, risc variable capture
            let z = newVar (vars e1 ++ vars e2)  -- Generez o variabilă nouă z
                body' = reduce y body (Var z)  -- Înlocuiesc y cu z în corpul funcției
            in Abs z (reduce x body' e2)  -- Continui substituția în corpul modificat
        | otherwise -> Abs y (reduce x body e2)  -- Dacă nu există conflict, reduc corpul normal
    -- Dacă am un macro, îl las neschimbat
    Macro s -> Macro s

-- 1.6.
-- Efectuează un pas de reducere normală
normalStep :: Lambda -> Lambda
normalStep e = case e of
    App f a -> case f of  -- Dacă am o aplicație (f a)
        -- Dacă f este o abstracție, pot face direct reducerea
        Abs x body -> reduce x body a
        -- Altfel, trebuie să reduc partea stângă sau partea dreaptă
        _ ->
            let f' = normalStep f in
            -- Mai întâi încerc să reduc f (partea stângă)
            if f /= f' then App f' a
            -- Dacă f nu s-a schimbat, reduc argumentul a
            else App f (normalStep a)
    -- Dacă am o abstracție, reduc corpul
    Abs x body -> Abs x (normalStep body)
    -- Dacă nu e aplicație sau abstracție, nu reduc nimic
    _ -> e

-- 1.7.
-- Efectuează un pas de reducere aplicativă
applicativeStep :: Lambda -> Lambda
applicativeStep expr = case expr of
    App e1 e2 ->  -- Dacă expresia este o aplicație (e1 e2)
      case e1 of
        Abs x body ->  -- Dacă partea stângă este o abstracție
        -- Dacă e2 (argumentul) este în formă normală, fac reducerea
        -- Altfel, întâi reduc argumentul
          if isNormalForm e2 then reduce x body e2 else App e1 (applicativeStep e2)
        -- Dacă e1 nu este o abstracție, încerc să îl reduc
        _ ->  
          let e1' = applicativeStep e1
          -- Dacă partea stângă s-a modificat, reconstruiesc aplicația
          -- Altfel, încerc reducerea pe partea dreaptă
          in if e1' /= e1 then App e1' e2 else App e1 (applicativeStep e2)
    -- Dacă expresia este o abstracție, încerc să reduc corpul
    Abs x body ->
      let body' = applicativeStep body
      -- Dacă corpul s-a modificat, îl înlocuiesc
      -- Altfel, nu fac nicio modificare
      in if body' /= body then Abs x body' else expr
    -- În orice alt caz nu se poate reduce
    _ -> expr

-- 1.8.
-- Aplică pas cu pas o strategie de reducere,
-- până când expresia ajunge în formă normală
-- Întoarce toți pașii intermediari sub formă de listă
simplify :: (Lambda -> Lambda) -> Lambda -> [Lambda]
simplify step e = case isNormalForm e of
    -- Dacă expresia e deja în formă normală, nu mai reduc nimic,
    -- așa că returnez o listă care conține doar expresia finală
    True -> [e]
    -- Altfel, adaug expresia curentă la listă și aplic funcția de step,
    -- apoi continui recursiv
    False -> e : simplify step (step e)

normal :: Lambda -> [Lambda]
normal = simplify normalStep

applicative :: Lambda -> [Lambda]
applicative = simplify applicativeStep
