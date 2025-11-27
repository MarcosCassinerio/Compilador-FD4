{-|
Module      : Global
Description : Define el estado global del compilador
Copyright   : (c) Mauro Jaskelioff, Guido Martínez, 2020.
License     : GPL-3
Maintainer  : mauro@fceia.unr.edu.ar
Stability   : experimental

-}
module Global where

import Lang

data GlEnv = GlEnv {
  glb :: [Decl TTerm],
  glbTy :: [(Name, Ty)],
  verbose :: Bool
}

-- ^ Entorno de tipado de declaraciones globales
tyEnv :: GlEnv -> [(Name, Ty)]
tyEnv g = map (\(Decl _ n ty b) -> (n, ty))  (glb g)

{-
 Tipo para representar las banderas disponibles en línea de comando.
-}
data Mode =
    Typecheck
  | Eval
  | InteractiveCEK
  | ByteCompile
  | RunVM
  | CC
data Conf = Conf {
    opt :: Bool,          --  ^ True, si estan habilitadas las optimizaciones.
    modo :: Mode
}

-- | Valor del estado inicial
initialEnv :: GlEnv
initialEnv = GlEnv [] [] False
