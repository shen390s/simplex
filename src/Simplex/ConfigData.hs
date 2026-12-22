{-# LANGUAGE Haskell2010 #-}

module Simplex.ConfigData (
        Config (..), defaultConfig
    ) where

import Simplex.Bib (BibEntry)

data Config = Config {
    doNumberSections :: Bool,
    doSectionsCutColumns :: Bool,
    doNewPageOnTopLevelHeading :: Bool,
    oColumns :: Int,
    oFigure :: Bool,
    oFigureNo :: Int,
    oBase :: String,
    oPage :: Int,
    oPages :: Int,
    oStandalone :: Bool,
    oLwarp :: Bool,
    oLuaOnly :: Bool,
    oLetter :: Bool,
    oLetterClosing :: String,
    oLetterSignature :: String,
    oToday :: String,
    oBib :: [BibEntry],
    oCites :: [String],
    oBibFile :: Maybe String,
    oBibStyle :: Maybe String,
    oCiteAll :: Bool,
    oHasParts :: Bool,
    oHasChapters :: Bool,
    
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
    oBase = "index",
    oPage = 0,
    oPages = 1,
    oStandalone = False,
    oLwarp = False,
    oLuaOnly = False,
    oLetter = False,
    oLetterClosing = "",
    oLetterSignature = "",
    oToday = "",
    oBib = [],
    oCites = [],
    oBibFile = Nothing,
    oBibStyle = Nothing,
    oCiteAll = False,
    oHasParts = False,
    oHasChapters = False,
    
    oImageWidth = Nothing,
    oImageHeight = Nothing,
    oImageScale = Nothing,
    oImageAngle = Nothing,
    oImagePage = Nothing,
    oImageTrim = Nothing
}

