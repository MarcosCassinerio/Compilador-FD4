module ClosureConvert where

import IR
import Lang
import Control.Monad.State (StateT (runStateT), get, put)
import Control.Monad.Writer
import Subst ( open, open2)

freshName :: String -> StateT Int (Writer [IrDecl]) String
freshName str = do
                    i <- get
                    _ <- put $ i+1
                    return $ str ++ "" ++ show i

tyToIrTy :: Ty -> IrTy
tyToIrTy (NatTy _) = IrInt
tyToIrTy (FunTy _ _ _) = IrFunTy

fvars2Ir :: [(Name, Ty)] -> [Ir]
fvars2Ir [] = []
fvars2Ir ((n, _):xs) = (IrVar n):(fvars2Ir xs)

letify :: String -> Ir -> [(Name, Ty)] -> Ir
letify clos b l = go 1 l
                where
                    go :: Int -> [(Name, Ty)] -> Ir
                    go _ [] = b
                    go i ((n, ty):xs) = IrLet n (tyToIrTy ty) (IrAccess (IrVar clos) (tyToIrTy ty) i) (go (i+1) xs)

closureConvert :: TTerm -> StateT Int (Writer [IrDecl]) Ir
closureConvert (V _ (Free name)) = return $ IrVar name
closureConvert (V _ (Global name)) = return $ IrGlobal name
closureConvert (V _ (Bound n)) = error "closureConvert: no deberia haber Bound"
closureConvert (Const _ c) = return $ IrConst c
closureConvert (Lam (_, fty) name ty t@(Sc1 body)) = do name' <- freshName ("lam_" ++ name)
                                                        clos <- freshName "clos"
                                                        body' <- closureConvert (open name t)
                                                        let fvars = freeVarsTT body
                                                            codef = IrFun name' (tyToIrTy fty) [(clos, IrClo), (name, tyToIrTy ty)]
                                                                    (letify clos body' fvars)
                                                        tell [codef]
                                                        return $ MkClosure name' (fvars2Ir fvars)
closureConvert (App (_, ty) t u) = do n <- freshName "app"
                                      t' <- closureConvert t
                                      u' <- closureConvert u
                                      return $ IrLet n IrClo t' (IrCall (IrAccess (IrVar n) IrFunTy 0) [IrVar n, u'] (tyToIrTy ty))
closureConvert (Print _ msg t) = do n <- freshName "print"
                                    t' <- closureConvert t
                                    return $ IrLet n IrInt t' (IrPrint msg (IrVar n))
closureConvert (BinaryOp _ op t u) = IrBinaryOp op <$> closureConvert t <*> closureConvert u
closureConvert (Fix _ f fty p pty s@(Sc2 body)) = do name <- freshName ("fix_" ++ f)
                                                     param <- freshName ("param_" ++ p)
                                                     clos <- freshName "clos"
                                                     body' <- closureConvert (open2 clos param s)
                                                     let fvars = freeVarsTT body
                                                         codef = IrFun name (tyToIrTy fty) [(clos, IrClo), (param, tyToIrTy pty)]
                                                                 (letify clos body' fvars)
                                                     tell [codef]
                                                     return $ MkClosure name (fvars2Ir fvars)
closureConvert (IfZ _ c t e) = do c' <- closureConvert c
                                  t' <- closureConvert t
                                  e' <- closureConvert e
                                  return $ IrIfZ c' t' e'
closureConvert (Let _ x xty t s) = do n <- freshName ("let_" ++ x)
                                      t' <- closureConvert t
                                      s' <- closureConvert (open n s)
                                      return $ IrLet n (tyToIrTy xty) t' s'

convertDecl :: Decl TTerm -> StateT Int (Writer [IrDecl]) ()
convertDecl (Decl _ n ty b) = do d <- IrVal n (tyToIrTy ty) <$> closureConvert b
                                 tell [d]

runCC :: [Decl TTerm] -> IrDecls
runCC xs = let ((_, _), irs) = runWriter (runStateT (mapM convertDecl xs) 0)
           in IrDecls irs