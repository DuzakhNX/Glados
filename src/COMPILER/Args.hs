-- |
-- Module      : COMPILER.Args
-- Description : Gestion des arguments pour le compilateur.
--
-- Ce module permet de parser et de valider les arguments passés au compilateur.
-- Les arguments définissent le mode d'exécution (LISP, compilation en bytecode, etc.)
-- ainsi que les fichiers d'entrée et de sortie.
--
-- ==== Fonctionnalités principales
-- - Définition des modes de fonctionnement.
-- - Parsing des arguments de la ligne de commande.
-- - Validation et génération des valeurs par défaut pour les arguments.

module COMPILER.Args 
        ( Args(..)
        , Mode(..)
        , parseArgs
        ) where

-- | Modes de fonctionnement possibles pour le compilateur.
data Mode = CompilerToBC      -- ^ Compilation vers du bytecode.
          | CompilerToInst    -- ^ Compilation vers des instructions lisibles.
          | VmExecutor        -- ^ Exécution sur une machine virtuelle.
          | Lisp              -- ^ Interpréteur LISP.
    deriving (Show, Eq)

-- | Structure représentant les arguments passés au compilateur.
data Args = Args
  { input  :: Maybe String  -- ^ Fichier d'entrée.
  , output :: Maybe String  -- ^ Fichier de sortie.
  , mode   :: Maybe Mode    -- ^ Mode d'exécution.
  } deriving (Show, Eq)

-- | Arguments par défaut pour le compilateur.
defaultArgs :: Args
defaultArgs = Args { input = Nothing, output = Nothing, mode = Nothing }

-- | Analyse et parse les options de la ligne de commande.
--
-- ==== Paramètres
-- - `[String]` : Liste des arguments de la ligne de commande.
-- - `Args` : Structure contenant les arguments analysés jusqu'à présent.
--
-- ==== Retour
-- - `Right Args` : Les arguments correctement analysés.
-- - `Left String` : Une erreur descriptive en cas d'argument invalide.
getOpts :: [String] -> Args -> Either String Args
getOpts [] args = Right args
getOpts ("-o":x:xs) args = getOpts xs (args { output = Just x })
getOpts ("--output":x:xs) args = getOpts xs (args { output = Just x })
getOpts ("--lisp":xs) args = getOpts xs (args { mode = Just Lisp })
getOpts ("--compilerToBC":xs) args = getOpts xs (args { mode = Just CompilerToBC })
getOpts ("--compilerToInst":xs) args = getOpts xs (args { mode = Just CompilerToInst })
getOpts ("--vmExecutor":xs) args = getOpts xs (args { mode = Just VmExecutor })
getOpts (('-':x):_) _ = Left $ "Invalid option: -" ++ x
getOpts (x:xs) args = case args of
    Args { input = Just _ } -> Left "Multiple input files specified."
    Args { input = Nothing } -> getOpts xs (args { input = Just x })

-- | Valide les erreurs potentielles dans les arguments fournis.
--
-- ==== Paramètres
-- - `Args` : Les arguments analysés.
--
-- ==== Retour
-- - `Right Args` : Les arguments validés.
-- - `Left String` : Une erreur descriptive en cas d'invalidité.
checkErrorArgs :: Args -> Either String Args
checkErrorArgs Args { mode = Nothing } = Left "No mode selected."
checkErrorArgs Args { mode = Just Lisp } = Right defaultArgs { mode = Just Lisp }
checkErrorArgs Args { input = Nothing } = Left "No file to compile or execute selected."
checkErrorArgs args = Right (ensureOutput args)

-- | Assure qu'un fichier de sortie par défaut est défini si aucun n'est spécifié.
--
-- ==== Paramètres
-- - `Args` : Les arguments analysés.
--
-- ==== Retour
-- Les arguments avec un fichier de sortie par défaut défini.
ensureOutput :: Args -> Args
ensureOutput args = case output args of
    Nothing -> args { output = Just "a.out" }
    Just _  -> args

-- | Parse la liste complète des arguments de la ligne de commande.
--
-- ==== Paramètres
-- - `[String]` : Liste des arguments.
--
-- ==== Retour
-- - `Right Args` : Arguments correctement analysés.
-- - `Left String` : Une erreur descriptive en cas de problème.
parseArgs :: [String] -> Either String Args
parseArgs str = case getOpts str defaultArgs of
    Right args -> checkErrorArgs args
    Left err -> Left err