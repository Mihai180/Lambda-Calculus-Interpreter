module Binding where

import Lambda

type Context = [(String, Lambda)]

data Line = Eval Lambda 
          | Binding String Lambda deriving (Eq)

instance Show Line where
    show (Eval l) = show l
    show (Binding s l) = s ++ " = " ++ show l

-- 3.1.
-- Evaluez o expresie lambda care poate conține macro-uri
simplifyCtx :: Context -> (Lambda -> Lambda) -> Lambda -> Either String [Lambda]
simplifyCtx ctx step expr = case expr of
    -- Dacă expresia este un macro
    Macro name ->
        case lookup name ctx of
            -- Dacă găsesc definiția în context, aplic funcția de simplificare
            Just e -> Right (simplify step e)
            -- Dacă macro-ul nu e definit, returnez o eroare
            Nothing -> Left "Macro nedefinit"
    -- Dacă nu e macro, nu încerc nimic: returnez expresia neschimbată ca listă
    _ -> Right [expr]

normalCtx :: Context -> Lambda -> Either String [Lambda]
normalCtx ctx = simplifyCtx ctx normalStep

applicativeCtx :: Context -> Lambda -> Either String [Lambda]
applicativeCtx ctx = simplifyCtx ctx applicativeStep
