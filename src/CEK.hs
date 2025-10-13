module CEK where

import Common
import Lang
import MonadFD4 ( MonadFD4, lookupDecl, failFD4, printFD4 )
import PPrint ( ppName )

data Val = VConst Int | VClos Clos
  deriving Show

data Clos = 
  CFun Env Name Ty TTerm
  | CFix Env Name Ty Name Ty TTerm
  deriving Show

type Env = [Val]

data Frame = 
    KArg Env TTerm
    | KApp Clos
    | KIfZ Env TTerm TTerm
    | KBinaryOp Env BinaryOp TTerm
    | KAppBinaryOp BinaryOp Val
    | KPrint String
    | KLet Env TTerm

type Kont = [Frame]

runCEK :: MonadFD4 m => TTerm -> m TTerm
runCEK t = do v <- search t [] []
              return $ val2tterm v

subst :: Env -> TTerm -> Int -> TTerm
subst e t@(V p (Bound i)) d = if i > d then val2tterm (e !! (i - d - 1)) else t
subst e (App p t1 t2) d = App p (subst e t1 d) (subst e t2 d)
subst e (IfZ p t1 t2 t3) d = IfZ p (subst e t1 d) (subst e t2 d) (subst e t3 d)
subst e (BinaryOp p op t1 t2) d = BinaryOp p op (subst e t1 d) (subst e t2 d)
subst e (Let p x ty t1 (Sc1 t2)) d = Let p x ty (subst e t1 d) (Sc1 (subst e t2 (d + 1)))
subst e (Lam p x ty (Sc1 t)) d = Lam p x ty (Sc1 (subst e t (d + 1)))
subst e (Fix p f fty x xty (Sc2 t)) d = Fix p f fty x xty (Sc2 (subst e t (d + 2)))
subst _ t _ = t

val2tterm :: Val -> TTerm
val2tterm (VConst n) = Const (NoPos, NatTy Nothing) (CNat n)
val2tterm (VClos (CFun env x ty t)) = Lam (NoPos, ty) x ty (Sc1 (subst env t 0))
val2tterm (VClos (CFix env f fty x ty t)) = Fix (NoPos, ty) f fty x ty (Sc2 (subst env t 1))

semOp :: BinaryOp -> Int -> Int -> Int
semOp Add x y =  x + y
semOp Sub x y = max 0 (x - y)

search :: MonadFD4 m => TTerm -> Env -> Kont -> m Val
search (Print _ s t) e k = search t e ((KPrint s) : k)
search (BinaryOp _ op t u) e k = search t e ((KBinaryOp e op u) : k)
search (IfZ _ c t u) e k = search c e ((KIfZ e t u) : k)
search (App _ t u) e k = search t e ((KArg e u) : k)
search (V _ (Bound i)) e k = destroy (e !! i) k
search (V _ (Global n)) e k = do t <- lookupDecl n
                                 case t of
                                   Nothing -> failFD4 $ "CEK: variable no declarada: " ++ ppName n
                                   Just t' -> search t' e k
search (Const _ (CNat n)) e k = destroy (VConst n) k
search (Lam _ x ty (Sc1 t)) e k = destroy (VClos (CFun e x ty t)) k
search (Fix _ f fty x xty (Sc2 t)) e k = destroy (VClos (CFix e f fty x xty t)) k
search (Let _ _ _ t (Sc1 u)) e k = search t e ((KLet e u) : k)
search _ _ _ = failFD4 "CEK: search caso imposible."

destroy :: MonadFD4 m => Val -> Kont -> m Val
destroy v [] = return v
destroy v@(VConst n) ((KPrint s) : k) = do printFD4 (s ++ show n)
                                           destroy v k
destroy v@(VConst n) ((KBinaryOp e op u) : k) = search u e ((KAppBinaryOp op v) : k)
destroy (VConst n) ((KAppBinaryOp op (VConst m)) : k) = destroy (VConst (semOp op m n)) k
destroy (VConst 0) ((KIfZ e t _) : k) = search t e k
destroy (VConst _) ((KIfZ e _ u) : k) = search u e k
destroy (VClos clos) ((KArg e t) : k) = search t e ((KApp clos) : k)
destroy v ((KApp (CFun e _ _ t)) : k) = search t (v : e) k
destroy v ((KApp f@(CFix e _ _ _ _ t)) : k) = search t (v : ((VClos f) : e)) k
destroy v ((KLet e t) : k) = search t (v : e) k
destroy _ _ = failFD4 "CEK: destroy caso imposible."