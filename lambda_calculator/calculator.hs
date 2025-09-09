import Data.Maybe (fromMaybe)

import Environment

infix 1 `alphaEq`
infix 1 `betaEq`

-- HELPERS --
-- lookup by second element of pair
lookup2 :: Eq b => b -> [(a,b)] -> Maybe a
lookup2 _           [] = Nothing
lookup2 x ((k,v):rest)
    | x == v    = Just k
    | otherwise = lookup2 x rest

freeVars :: Expr -> [Symb]
freeVars = helper [] where
    helper bVars (Var a)
        | a `elem` bVars     = []
        | otherwise          = [a]

    helper bVars (t1 :@ t2)  = l1' ++ l2 where
        l1  = helper bVars t1
        l2  = helper bVars t2
        l1' = filter (`notElem` l2) l1
    helper bVars (Lam s t) = helper (s:bVars) t


boundVars :: Expr -> [Symb]
boundVars (Var s)    = []
boundVars (t1 :@ t2) = boundVars t1 ++ boundVars t2
boundVars (Lam a t)  = a : boundVars t
 

-- takes substitution expression (n) and target expression (m),
-- then returns mNew, such that substitution of n into m could
-- be done without collisions.
resolveCollisions :: Expr -> Expr -> Expr
resolveCollisions n m =
    let fVarsL   = freeVars  n :: [Symb]
        bVarsR   = boundVars m :: [Symb]
        bChanges = getChanges fVarsL bVarsR [] where
            -- getChanges :: Expr -> Expr -> [(Symb, Symb)]
            getChanges   _       [] bChanges = bChanges
            getChanges fVs (bV:bVs) bChanges = getChanges fVs bVs ((bV,bVnew):bChanges) where
                bVnew = case bV `notElem` fVs of
                    True  -> bV
                    False -> rename bV where
                        rename bV
                            | (bV `notElem` fVs) && (bV `notElem` bVs) && (lookup2 bV bChanges == Nothing) = bV
                            | otherwise                                                                    = rename $ bV ++ "'"
    in  reconstruct m bChanges [] where
        reconstruct :: Expr -> [(Symb, Symb)] -> [Symb] -> Expr
        reconstruct (Var s) bChanges bVars = if s `elem` bVars
            then
                Var $ fromMaybe s (lookup s bChanges)
            else
                Var s
        reconstruct (t1 :@ t2) bChanges bVars = reconstruct t1 bChanges bVars :@ reconstruct t2 bChanges bVars
        reconstruct  (Lam s t) bChanges bVars = Lam sNew tNew where
            sNew = fromMaybe s (lookup s bChanges)
            tNew = reconstruct t bChanges (s:bVars)
-- HELPERS --


subst :: Symb -> Expr -> Expr -> Expr 
subst v n m =
    let mNew = resolveCollisions n m
    in  subst' v n mNew [] where
        subst' v n (Var y)    bVars = if (v == y) && (y `notElem` bVars) then n else Var y
        subst' v n (t1 :@ t2) bVars = subst' v n t1 bVars :@ subst' v n t2 bVars
        subst' v n (Lam y t)  bVars = Lam y (subst' v n t (y:bVars))


-- Alpha Equivalence
alphaEq :: Expr -> Expr -> Bool
alphaEq m n = (freeVars m == freeVars n) &&
              (length (boundVars m) == length (boundVars n)) &&
              (alphaEq' m n) where
                alphaEq' (Var x)    (Var y)    = x == y
                alphaEq' (x1 :@ x2) (y1 :@ y2) = (x1 `alphaEq` y1) && (x2 `alphaEq` y2)
                alphaEq' (Lam x tx) (Lam y ty) = tx `alphaEq` tyNew where
                    tyNew = if x == y
                        then
                            ty
                        else
                            subst y (Var x) ty
                alphaEq' _           _         = False


-- Single Beta Reduction
reduceOnce :: Expr -> Maybe Expr
reduceOnce (Var _)             = Nothing
reduceOnce (Lam s t)           = Lam s <$> reduceOnce t
reduceOnce (l :@ r)
    | Lam s t1 <- l            = Just $ subst s r t1
    | Just t1  <- reduceOnce l = Just $ t1 :@ r
    | Just t2  <- reduceOnce r = Just $ l  :@ t2
    | otherwise                = Nothing


-- Normal Form Reduction
nf :: Expr -> Expr 
nf t = maybe t nf (reduceOnce t)


-- Beta Equivalence
betaEq :: Expr -> Expr -> Bool 
betaEq n m = nf n `alphaEq` nf m
