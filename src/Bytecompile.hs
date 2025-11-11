{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-|
Module      : Bytecompile
Description : Compila a bytecode. Ejecuta bytecode.
Copyright   : (c) Mauro Jaskelioff, Guido Martínez, 2020.
License     : GPL-3
Maintainer  : mauro@fceia.unr.edu.ar
Stability   : experimental

Este módulo permite compilar módulos a la Macchina. También provee
una implementación de la Macchina para ejecutar el bytecode.
-}
module Bytecompile
  (Bytecode, runBC, bcWrite, bcRead, bytecompileModule, showBC)
 where

import Lang
import MonadFD4
import Common
import Subst ( close, shiftBound )

import qualified Data.ByteString.Lazy as BS
import Data.Binary ( Word32, Binary(put, get), decode, encode )
import Data.Binary.Put ( putWord32le )
import Data.Binary.Get ( getWord32le, isEmpty )

import Data.List (intercalate)
import Data.Char

type Env = [Val]

data Val = I Int | Fun Env Bytecode | RA Env Bytecode
  deriving Show

type Opcode = Int
type Bytecode = [Int]

newtype Bytecode32 = BC { un32 :: [Word32] }

{- Esta instancia explica como codificar y decodificar Bytecode de 32 bits -}
instance Binary Bytecode32 where
  put (BC bs) = mapM_ putWord32le bs
  get = go
    where go =
           do
            empty <- isEmpty
            if empty
              then return $ BC []
              else do x <- getWord32le
                      BC xs <- go
                      return $ BC (x:xs)

{- Estos sinónimos de patrón nos permiten escribir y hacer
pattern-matching sobre el nombre de la operación en lugar del código
entero, por ejemplo:

   f (CALL : cs) = ...

 Notar que si hubieramos escrito algo como
   call = 5
 no podríamos hacer pattern-matching con `call`.

 En lo posible, usar estos códigos exactos para poder ejectutar un
 mismo bytecode compilado en distintas implementaciones de la máquina.
-}
pattern NULL     = 0
pattern RETURN   = 1
pattern CONST    = 2
pattern ACCESS   = 3
pattern FUNCTION = 4
pattern CALL     = 5
pattern ADD      = 6
pattern SUB      = 7
pattern FIX      = 9
pattern STOP     = 10
pattern SHIFT    = 11
pattern DROP     = 12
pattern PRINT    = 13
pattern PRINTN   = 14
pattern JUMP     = 15
pattern CJUMP    = 16
pattern TAILCALL = 17

--función util para debugging: muestra el Bytecode de forma más legible.
showOps :: Bytecode -> [String]
showOps [] = []
showOps (NULL:xs)        = "NULL" : showOps xs
showOps (RETURN:xs)      = "RETURN" : showOps xs
showOps (CONST:i:xs)     = ("CONST " ++  show i) : showOps xs
showOps (ACCESS:i:xs)    = ("ACCESS " ++ show i) : showOps xs
showOps (FUNCTION:i:xs)  = ("FUNCTION len=" ++ show i) : showOps xs
showOps (CALL:xs)        = "CALL" : showOps xs
showOps (ADD:xs)         = "ADD" : showOps xs
showOps (SUB:xs)         = "SUB" : showOps xs
showOps (FIX:xs)         = "FIX" : showOps xs
showOps (STOP:xs)        = "STOP" : showOps xs
showOps (JUMP:i:xs)      = ("JUMP off=" ++ show i) : showOps xs
showOps (SHIFT:xs)       = "SHIFT" : showOps xs
showOps (DROP:xs)        = "DROP" : showOps xs
showOps (PRINT:xs)       = let (msg,_:rest) = span (/=NULL) xs
                           in ("PRINT " ++ show (bc2string msg)) : showOps rest
showOps (PRINTN:xs)      = "PRINTN" : showOps xs
showOps (ADD:xs)         = "ADD" : showOps xs
showOps (CJUMP:xs)       = "CJUMP" : showOps xs
showOps (TAILCALL:xs)    = "TAILCALL" : showOps xs
showOps (x:xs)           = show x : showOps xs

showBC :: Bytecode -> String
showBC = intercalate "; " . showOps

isAccess0 :: TTerm -> Bool
isAccess0 t' = isAccess0' 0 t'
  where
    isAccess0' n (V _ (Bound i)) = i == n
    isAccess0' n (Lam _ _ _ (Sc1 t)) = isAccess0' (n + 1) t
    isAccess0' n (App _ t u) = isAccess0' n t || isAccess0' n u
    isAccess0' n (Print _ _ t) = isAccess0' n t
    isAccess0' n (BinaryOp _ _ t u) = isAccess0' n t || isAccess0' n u
    isAccess0' n (Fix _ _ _ _ _ (Sc2 t)) = isAccess0' (n + 2) t
    isAccess0' n (IfZ _ c t u) = isAccess0' n c || isAccess0' n t || isAccess0' n u
    isAccess0' n (Let _ _ _ t (Sc1 u)) = isAccess0' n t || isAccess0' (n + 1) u
    isAccess0' _ _ = False

bcc :: MonadFD4 m => TTerm -> m Bytecode
bcc (V _ (Bound i)) = return [ACCESS, i]
bcc (Const _ (CNat n)) = return [CONST, n]
bcc (Lam _ x _ (Sc1 t)) = do b <- bct t
                             return $ [FUNCTION, length b] ++ b
bcc (App _ t u) = do b1 <- bcc t
                     b2 <- bcc u
                     return $ b1 ++ b2 ++ [CALL] 
bcc (Print _ s t) = do b <- bcc t
                       return $ b ++ [PRINT] ++ string2bc s ++ [NULL, PRINTN]
bcc (BinaryOp _ op t u) = do b1 <- bcc t
                             b2 <- bcc u
                             case op of
                               Add -> return $ b1 ++ b2 ++ [ADD]
                               Sub -> return $ b1 ++ b2 ++ [SUB]
bcc (Fix _ _ _ _ _ (Sc2 t)) = do b <- bct t
                                 return $ [FUNCTION, length b] ++ b ++ [FIX]
bcc (IfZ _ c t u) = do bc <- bcc c
                       bt <- bcc t
                       bu <- bcc u
                       return $ bc ++ [CJUMP, 2 + length bt] ++ bt ++ [JUMP, length bu] ++ bu
bcc (Let _ _ _ t (Sc1 u)) | isAccess0 u = do bt <- bcc t
                                             bu <- bcc u
                                             return $ bt ++ [SHIFT] ++ bu ++ [DROP]
                          | otherwise = do bt <- bcc t
                                           bu <- bcc (shiftBound u)
                                           return $ bt ++ [SHIFT, DROP] ++ bu
bcc t = failFD4 ("bcc: termino desconocido " ++ show t)

bct :: MonadFD4 m => TTerm -> m Bytecode
bct (App _ t u) = do 
                      bt <- bcc t
                      bu <- bcc u
                      return $ bt ++ bu ++ [TAILCALL]
bct (IfZ _ c t u) = do bc <- bcc c
                       bt <- bct t
                       bu <- bct u
                       return $ bc ++ [CJUMP, length bt] ++ bt ++ bu
bct (Let _ _ _ t (Sc1 u)) | isAccess0 u = do bt <- bcc t
                                             bu <- bct u
                                             return $ bt ++ [SHIFT] ++ bu
                          | otherwise = do bt <- bcc t
                                           bu <- bct (shiftBound u)
                                           return $ bt ++ [SHIFT, DROP] ++ bu
bct t = do b <- bcc t
           return $ b ++ [RETURN]

bcStart :: MonadFD4 m => TTerm -> m Bytecode
bcStart (Let _ _ _ t (Sc1 u)) | isAccess0 u = do bt <- bcc t
                                                 bu <- bcStart u
                                                 return $ bt ++ [SHIFT] ++ bu
                              | otherwise = do bt <- bcc t
                                               bu <- bcStart (shiftBound u)
                                               return $ bt ++ [SHIFT, DROP] ++ bu
bcStart (IfZ _ c t u) = do bc <- bcc c
                           bt <- bcStart t
                           bu <- bcStart u
                           return $ bc ++ [CJUMP, 1 + length bt] ++ bt ++ [STOP] ++ bu
bcStart t = bcc t

-- ord/chr devuelven los codepoints unicode, o en otras palabras
-- la codificación UTF-32 del caracter.
string2bc :: String -> Bytecode
string2bc = map ord

bc2string :: Bytecode -> String
bc2string = map chr

decl2let :: Module -> TTerm
decl2let [] = error "decl2let: módulo vacío"
decl2let [(Decl _ x ty t)] = t
decl2let ((Decl _ x ty t) : xs) = Let (NoPos, ty) x ty t (close x (decl2let xs))

global2free :: TTerm -> TTerm
global2free (V p (Global n)) = V p (Free n)
global2free (Lam p x ty (Sc1 t)) = Lam p x ty (Sc1 (global2free t))
global2free (App p t u) = App p (global2free t) (global2free u)
global2free (Print p s t) = Print p s (global2free t)
global2free (BinaryOp p op t u) = BinaryOp p op (global2free t) (global2free u)
global2free (Fix p f fty x xty (Sc2 t)) = Fix p f fty x xty (Sc2 (global2free t))
global2free (IfZ p c t e) = IfZ p (global2free c) (global2free t) (global2free e)
global2free (Let p x ty t (Sc1 u)) = Let p x ty (global2free t) (Sc1 (global2free u))
global2free t = t

declgl2fr :: Decl TTerm -> Decl TTerm
declgl2fr (Decl p n ty t) = Decl p n ty (global2free t)

bytecompileModule :: MonadFD4 m => Module -> m Bytecode
bytecompileModule m = do printFD4 (show m)
                         b <- bcStart (decl2let (map declgl2fr m))
                         return $ b ++ [STOP]

-- | Toma un bytecode, lo codifica y lo escribe un archivo
bcWrite :: Bytecode -> FilePath -> IO ()
bcWrite bs filename = BS.writeFile filename (encode $ BC $ fromIntegral <$> bs)

---------------------------
-- * Ejecución de bytecode
---------------------------

-- | Lee de un archivo y lo decodifica a bytecode
bcRead :: FilePath -> IO Bytecode
bcRead filename = (map fromIntegral <$> un32) . decode <$> BS.readFile filename

runBC :: MonadFD4 m => Bytecode -> m ()
runBC bc = runMacchina bc [] []

semOp :: BinaryOp -> Int -> Int -> Int
semOp Add x y =  x + y
semOp Sub x y = max 0 (x - y)

runMacchina :: MonadFD4 m => Bytecode -> Env -> [Val] -> m ()
runMacchina (CONST : n : c) e s = runMacchina c e (I n : s)
runMacchina (ADD : c) e (I m : I n : s) = runMacchina c e (I (semOp Add n m) : s)
runMacchina (SUB : c) e (I m : I n : s) = runMacchina c e (I (semOp Sub n m) : s)
runMacchina (ACCESS : i : c) e s = runMacchina c e ((e !! i) : s)
runMacchina (CALL : c) e (v : Fun e' b : s) = runMacchina b (v : e') (RA e c : s)
runMacchina (FUNCTION : len : c) e s = runMacchina (drop len c) e (Fun e (take len c) : s)
runMacchina (RETURN : _) _ (v : RA e c : s) = runMacchina c e (v : s)
runMacchina (SHIFT : c) e (v : s) = runMacchina c (v : e) s
runMacchina (DROP : c) (v : e) s = runMacchina c e s
runMacchina (PRINTN : c) e (I n : s) = do printFD4 (show n)
                                          runMacchina c e (I n : s)
runMacchina (PRINT : c) e s = let (msg, _:rest) = span (/=NULL) c
                              in do printInlineFD4 $ bc2string msg
                                    runMacchina rest e s
runMacchina (FIX : c) e (Fun e' c' : s) = let efix = (Fun efix c') : e
                                          in runMacchina c e (Fun efix c' : s)
runMacchina (CJUMP : len : c) e (I n : s) = if n == 0
                                            then runMacchina c e s
                                            else runMacchina (drop len c) e s
runMacchina (JUMP : len : c) e s = runMacchina (drop len c) e s
runMacchina (STOP : _) _ _ = return ()
runMacchina (TAILCALL : _) _ (v : Fun e' b : s) = runMacchina b (v : e') s
runMacchina c e s = failFD4 $ "runMacchina: estado inválido" ++ showBC c ++ show e ++ show s