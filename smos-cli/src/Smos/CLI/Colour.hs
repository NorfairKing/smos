{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Smos.CLI.Colour where

import Autodocodec
import Control.Arrow (left)
import OptEnvConf
import Text.Colour
import Text.Colour.Code
import Text.Colour.Layout

data TableBackgroundConfiguration
  = TableBackgroundConfigurationUse !TableBackground
  | TableBackgroundConfigurationNo
  deriving (Show)

instance HasCodec TableBackgroundConfiguration where
  codec = dimapCodec f g $ eitherCodec nullCodec codec
    where
      f = \case
        Left () -> TableBackgroundConfigurationNo
        Right tb -> TableBackgroundConfigurationUse tb
      g = \case
        TableBackgroundConfigurationNo -> Left ()
        TableBackgroundConfigurationUse tb -> Right tb

instance HasCodec TableBackground where
  codec =
    dimapCodec f g $
      eitherCodec
        (codec <?> "A single background colour")
        ( object "Bicolour" $
            (,)
              <$> optionalFieldOrNull "even" "background for even-numbered table-rows (0-indexed)" .= fst
              <*> optionalFieldOrNull "odd" "background for odd-numbered table-rows" .= snd
        )
    where
      f = \case
        Left c -> SingleColour c
        Right (e, o) -> Bicolour e o
      g = \case
        SingleColour c -> Left c
        Bicolour e o -> Right (e, o)

instance HasCodec Colour where
  codec =
    named "Colour" $
      dimapCodec from to $
        eitherCodec colour8Codec $
          eitherCodec colour8BitCodec colour24BitCodec
    where
      from = \case
        Left (i, tc) -> Colour8 i tc
        Right (Left w) -> Colour8Bit w
        Right (Right (r, g, b)) -> Colour24Bit r g b
      to = \case
        Colour8 i tc -> Left (i, tc)
        Colour8Bit w -> Right (Left w)
        Colour24Bit r g b -> Right (Right (r, g, b))
      colour8Codec =
        bimapCodec
          (left renderColour8ParseError . parseColour8)
          ( \(intensity, colour8) ->
              mconcat
                [ case intensity of
                    Dull -> ""
                    Bright -> "bright ",
                  case colour8 of
                    Black -> "black"
                    Red -> "red"
                    Green -> "green"
                    Yellow -> "yellow"
                    Blue -> "blue"
                    Magenta -> "magenta"
                    Cyan -> "cyan"
                    White -> "white"
                ]
          )
          codec
      colour8BitCodec =
        codec
          <??> [ "Set this to a number between 0 and 255 that represents the colour that you want from the 8-bit colour schema.",
                 "See this overview on wikipedia for more information:",
                 "https://en.wikipedia.org/wiki/ANSI_escape_code#8-bit"
               ]
      colour24BitCodec =
        object "Colour24Bit" $
          let r (x, _, _) = x
              g (_, x, _) = x
              b (_, _, x) = x
           in (,,)
                <$> requiredField "red" "The red component, [0..255]" .= r
                <*> requiredField "green" "The green component, [0..255]" .= g
                <*> requiredField "blue" "The blue component, [0..255]" .= b

defaultColourSettings :: ColourSettings
defaultColourSettings =
  ColourSettings
    { colourSettingsBackground =
        TableBackgroundConfigurationUse (Bicolour (Just (Colour8Bit 234)) (Just (Colour8Bit 235)))
    }

data ColourSettings = ColourSettings
  { colourSettingsBackground :: !TableBackgroundConfiguration
  }

instance OptEnvConf.HasParser ColourSettings where
  settingsParser = parseColourSettings

{-# ANN parseColourSettings ("NOCOVER" :: String) #-}
parseColourSettings :: OptEnvConf.Parser ColourSettings
parseColourSettings = subAll "colour" $ do
  colourSettingsBackground <-
    setting
      [ help "Table background colours",
        conf "background",
        value $ colourSettingsBackground defaultColourSettings
      ]
  pure ColourSettings {..}

data Colour8ParseError
  = Colour8ParseErrorUnknownColour !String
  | Colour8ParseErrorUnknownIntensity !String
  | Colour8ParseErrorNotOneOrTwoWords

renderColour8ParseError :: Colour8ParseError -> String
renderColour8ParseError = \case
  Colour8ParseErrorUnknownColour s -> concat ["Unknown colour: ", s]
  Colour8ParseErrorUnknownIntensity s -> concat ["Unknown colour intensity: ", s]
  Colour8ParseErrorNotOneOrTwoWords -> "Specify a terminal colour as two words, e. g. 'dull red' or 'bright blue'."

parseColour8 :: String -> Either Colour8ParseError (ColourIntensity, TerminalColour)
parseColour8 t = do
  let colourCase :: String -> Either Colour8ParseError TerminalColour
      colourCase = \case
        "black" -> Right Black
        "red" -> Right Red
        "green" -> Right Green
        "yellow" -> Right Yellow
        "blue" -> Right Blue
        "magenta" -> Right Magenta
        "cyan" -> Right Cyan
        "white" -> Right White
        s -> Left $ Colour8ParseErrorUnknownColour s
  case words t of
    [colourStr] -> (,) Dull <$> colourCase colourStr
    [intensityStr, colourStr] -> do
      intensity <- case intensityStr of
        "bright" -> Right Bright
        "dull" -> Right Dull
        _ -> Left $ Colour8ParseErrorUnknownIntensity intensityStr
      (,) intensity <$> colourCase colourStr
    _ -> Left Colour8ParseErrorNotOneOrTwoWords
