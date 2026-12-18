{-# LANGUAGE Haskell2010
    , TypeSynonymInstances
    , FlexibleInstances
 #-}

module Simplex.Commands (
        Cmd (..), Command (..), image
    ) where

import Simplex.ConfigData

import Data.Maybe
import Data.List

-- | A command of the language: how many arguments it uses (@Nothing@ for
-- any number), and what it does.  The arity lets the translator point out
-- arguments that are ignored.
data Cmd = Cmd {
        cmdArity :: Maybe Int
    ,   cmdRun   :: Config -> [String] -> (Config, String)
    }

class Command a where
    (~>) :: String -> a -> (String, Cmd)

instance Command Cmd where
    a ~> c = (a, c)

instance Command String where
    a ~> b = (a, Cmd (Just 0) (\o _ -> (o, b)))

instance Command (Config -> [String] -> (Config, String)) where
    a ~> f = (a, Cmd Nothing f)

instance Command (Config -> [String] -> String) where
    a ~> f = (a, Cmd Nothing (\o x -> (o, f o x)))

instance Command (Config -> (Config, String)) where
    a ~> f = (a, Cmd (Just 0) (\o _ -> f o))

instance Command (Config -> String) where
    a ~> f = (a, Cmd (Just 0) (\o _ -> (o, f o)))

instance Command (Config -> String -> (Config, String)) where
    a ~> f = (a, Cmd (Just 1) (\o x -> case x of { [] -> (o, ""); (y:_) -> f o y }))

instance Command (Config -> String -> Config) where
    a ~> f = (a, Cmd (Just 1) (\o x -> case x of { [] -> (o, ""); (y:_) -> (f o y, "") }))

instance Command (Config -> String -> String -> Config) where
    a ~> f = (a, Cmd (Just 2) (\o x -> if length x < 2 then (o, "") else (f o (x !! 0) (x !! 1), "")))

instance Command (Config -> String -> String -> String -> Config) where
    a ~> f = (a, Cmd (Just 3) (\o x -> if length x < 3 then (o, "")
                               else (f o (x !! 0) (x !! 1) (x !! 2), "")))

instance Command (Config -> String -> String -> String -> String -> Config) where
    a ~> f = (a, Cmd (Just 4) (\o x -> if length x < 4 then (o, "")
                               else (f o (x !! 0) (x !! 1) (x !! 2) (x !! 3), "")))

instance Command (String -> String) where
    a ~> f = (a, Cmd (Just 1) (\o x -> (o, case x of { [] -> ""; (y:_) -> f y })))

instance Command (Config -> Config) where
    a ~> f = (a, Cmd (Just 0) (\o _ -> (f o, "")))

instance Command ([String] -> String) where
    a ~> f = (a, Cmd Nothing (\o x -> (o, f x)))

image :: Config -> [String] -> (Config, String)
image opt (x:_xs) = (opt, "\\includegraphics" ++ getOpts ++ "{" ++ x ++ "}\n")
    where
        getOpts = if null opts' then ""
                  else "[" ++ (concat $ intersperse "," $ map (\(a,b) -> a ++ "=" ++ b) $ opts') ++ "]"
        opts' = opts 1
        opts 1 = if isJust (oImageWidth opt)
                 then ("width", fromJust (oImageWidth opt)) : opts 2
                 else opts 2
        opts 2 = if isJust (oImageHeight opt)
                 then ("height", fromJust (oImageHeight opt)) : opts 3
                 else opts 3
        opts 3 = if isJust (oImageAngle opt)
                 then ("angle", fromJust (oImageAngle opt)) : opts 4
                 else opts 4
        opts 4 = if isJust (oImageScale opt)
                 then ("scale", fromJust (oImageScale opt)) : opts 5
                 else opts 5
        opts 5 = if isJust (oImagePage opt)
                 then ("page", fromJust (oImagePage opt)) : opts 6
                 else opts 6
        opts 6 = if isJust (oImageTrim opt)
                 then ("clip", "true")
                    : ("trim", (\(l,b,r,t) -> l ++ " " ++ b ++ " " ++ r ++ " " ++ t)
                               $ fromJust (oImageTrim opt)) : opts 7
                 else opts 7
        opts _ = []
image opt _ = (opt, "")


