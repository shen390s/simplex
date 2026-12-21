{-# LANGUAGE Haskell2010 #-}

module Simplex.ConfigData (
        Config (..), defaultConfig
    ) where

data Config = Config {
    doNumberSections :: Bool,
    doSectionsCutColumns :: Bool,
    doNewPageOnTopLevelHeading :: Bool,
    oColumns :: Int,
    oFigure :: Bool,
    oFigureNo :: Int,
    oStandalone :: Bool,
    oHtml :: Bool,
    oLetter :: Bool,
    oLetterClosing :: String,
    
    oImageWidth :: Maybe String,
    oImageHeight :: Maybe String,
    oImageScale :: Maybe String,
    oImageAngle :: Maybe String,
    oImagePage :: Maybe String,
    oImageTrim :: Maybe (String, String, String, String)
}

defaultConfig = Config {
    doNumberSections = False,
    doSectionsCutColumns = True,
    doNewPageOnTopLevelHeading = False,
    oColumns = 0,
    oFigure = False,
    oFigureNo = 0,
    oStandalone = False,
    oHtml = False,
    oLetter = False,
    oLetterClosing = "",
    
    oImageWidth = Nothing,
    oImageHeight = Nothing,
    oImageScale = Nothing,
    oImageAngle = Nothing,
    oImagePage = Nothing,
    oImageTrim = Nothing
}

