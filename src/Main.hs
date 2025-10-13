{-# LANGUAGE RecordWildCards #-}

{-|
Module      : Main
Description : Compilador de FD4.
Copyright   : (c) Mauro Jaskelioff, Guido Martínez, 2020.
License     : GPL-3
Maintainer  : mauro@fceia.unr.edu.ar
Stability   : experimental
-}

module Main where

import Control.Monad.Trans
import Data.Char ( isSpace )
import Control.Exception ( catch , IOException )
import System.IO ( hPrint, stderr, hPutStrLn )

import System.Exit ( exitWith, ExitCode(ExitFailure) )
import Options.Applicative

import Global
import Errors
import Lang
import Parse ( P, program, runP )
import Elab ( elabDecl, elabType )
import Eval ( eval )
import PPrint ( ppDecl )
import MonadFD4
import TypeChecker ( tcDecl )
import CEK ( runCEK )

-- | Parser de banderas
parseMode :: Parser (Mode, Bool, Bool)
parseMode = (,,) <$>
      (flag' Typecheck ( long "typecheck" <> short 't' <> help "Chequear tipos e imprimir el término")
      <|> flag Eval Eval (long "eval" <> short 'e' <> help "Evaluar programa")
      <|> flag' InteractiveCEK (long "interactiveCEK" <> short 'k' <> help "Ejecutar en forma interactiva con CEK")

      )
   <*> pure False
   <*> switch (long "verbose" <> short 'v' <> help "Mostrar información extra (verbose)")

-- | Parser de opciones general, consiste de un modo y una lista de archivos a procesar
parseArgs :: Parser (Mode, Bool, Bool, [FilePath])
parseArgs = (\(a, b, c) d -> (a, b, c, d)) <$> parseMode <*> many (argument str (metavar "FILES..."))

main :: IO ()
main = execParser opts >>= go
  where
    opts = info (parseArgs <**> helper)
      ( fullDesc
     <> progDesc "Compilador de FD4"
     <> header "Compilador de FD4 de la materia Compiladores 2025" )

    go :: (Mode, Bool, Bool, [FilePath]) -> IO ()
    go (m, opt, verbose, files) =
              runOrFail (Conf opt m) $ setVerbose verbose >> mapM_ compileFile files

runOrFail :: Conf -> FD4 a -> IO a
runOrFail c m = do
  r <- runFD4 m c
  case r of
    Left err -> do
      liftIO $ hPrint stderr err
      exitWith (ExitFailure 1)
    Right v -> return v


loadFile ::  MonadFD4 m => FilePath -> m [SDecl]
loadFile f = do
    let filename = reverse(dropWhile isSpace (reverse f))
    x <- liftIO $ catch (readFile filename)
               (\e -> do let err = show (e :: IOException)
                         hPutStrLn stderr ("No se pudo abrir el archivo " ++ filename ++ ": " ++ err)
                         return "")
    parseIO filename program x

compileFile ::  MonadFD4 m => FilePath -> m ()
compileFile f = do
    decls <- loadFile f
    mapM_ handleDecl decls

parseIO ::  MonadFD4 m => String -> P a -> String -> m a
parseIO filename p x = case runP p x filename of
                  Left e  -> throwError (ParseErr e)
                  Right r -> return r

evalDecl :: MonadFD4 m => Decl TTerm -> m (Decl TTerm)
evalDecl (Decl p x t e) = do
    e' <- eval e
    return (Decl p x t e')

runCEKDecl :: MonadFD4 m => Decl TTerm -> m (Decl TTerm)
runCEKDecl (Decl p x t e) = do
    e' <- runCEK e
    return $ Decl p x t e'

handleDecl ::  MonadFD4 m => SDecl -> m ()
handleDecl d@(SDType _ _ _) = do tyToGlb d
      where
        tyToGlb :: MonadFD4 m => SDecl -> m ()
        tyToGlb t@(SDType _ n sty) = do ty <- elabType sty
                                        case ty of
                                          NatTy _ -> addTy (n, (NatTy (Just n)))
                                          FunTy t1 t2 _ -> addTy (n, (FunTy t1 t2 (Just n)))
        tyToGlb _ = failFD4 "Typecheck: No es un tipo"
handleDecl d@(SDDecl _ _ _ _) = do
        m <- getMode
        case m of
          Typecheck -> do
              td <- typecheckDecl d
              addDecl td
              ppterm <- ppDecl td
              printFD4 ppterm
          Eval -> do
              td <- typecheckDecl d
              ed <- evalDecl td
              addDecl ed
          InteractiveCEK -> do 
              td <- typecheckDecl d
              ed <- runCEKDecl td
              ppterm <- ppDecl ed
              printVerbose ppterm
              addDecl ed
      where
        typecheckDecl :: MonadFD4 m => SDecl -> m (Decl TTerm)
        typecheckDecl decl@(SDDecl _ _ _ _) = do d' <- elabDecl decl
                                                 tcDecl d'
        typecheckDecl _ = failFD4 "Typecheck: No es una declaracion"
