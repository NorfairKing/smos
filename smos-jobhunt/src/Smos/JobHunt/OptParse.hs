{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Smos.JobHunt.OptParse
  ( Instructions (..),
    Dispatch (..),
    InitSettings (..),
    SendEmailSettings (..),
    Settings (..),
    getInstructions,
  )
where

import Control.Arrow (left)
import Control.Monad.Logger
import Data.Maybe
import Data.Password.Bcrypt
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word
import Network.Socket
import OptEnvConf
import Path
import Path.IO
import Paths_smos_jobhunt
import Smos.CLI.OptParse
import Smos.Data
import Smos.Directory.Resolution
import Smos.Report.Time
import Text.Megaparsec (errorBundlePretty)

getInstructions :: IO Instructions
getInstructions = runSettingsParser version "Smos' jobhunt tool"

data Instructions
  = Instructions
      !Dispatch
      !Settings

instance HasParser Instructions where
  settingsParser =
    withSmosConfig $
      Instructions
        <$> settingsParser
        <*> settingsParser

data Dispatch
  = DispatchInit !InitSettings
  | DispatchSendEmail !SendEmailSettings

instance HasParser Dispatch where
  settingsParser =
    commands
      [ command "init" "Initiate an application process" $
          DispatchInit <$> settingsParser,
        command "email" "Initiate an application process by sending an email" $
          DispatchSendEmail <$> settingsParser
      ]

data InitSettings = InitSettings
  { initSettingsCompany :: !Text,
    initSettingsContactName :: !(Maybe Text),
    initSettingsContactEmail :: !(Maybe Text),
    initSettingsUrl :: !(Maybe Text)
  }

instance HasParser InitSettings where
  settingsParser = parseInitSettings

{-# ANN parseInitSettings ("NOCOVER" :: String) #-}
parseInitSettings :: OptEnvConf.Parser InitSettings
parseInitSettings = do
  initSettingsCompany <-
    setting
      [ help "The company you just applied to",
        argument,
        reader str,
        metavar "COMPANY"
      ]
  initSettingsContactName <-
    optional $
      setting
        [ help "The name of your contact at the company",
          reader str,
          option,
          long "name",
          short 'n',
          metavar "NAME"
        ]
  initSettingsContactEmail <-
    optional $
      setting
        [ help "Email address of the contact",
          reader str,
          option,
          short 'e',
          long "email",
          metavar "EMAIL_ADDRESS"
        ]
  initSettingsUrl <-
    optional $
      setting
        [ help "The url of the job ad",
          reader str,
          option,
          short 'u',
          long "url",
          metavar "URL"
        ]
  pure InitSettings {..}

data SendEmailSettings = SendEmailSettings
  { sendEmailSettingsToAddress :: !Text,
    sendEmailSettingsToName :: !(Maybe Text),
    sendEmailSettingsCompany :: !(Maybe Text),
    sendEmailSettingsUrl :: !(Maybe Text),
    sendEmailSettingSubjectTemplateFile :: !(Path Abs File),
    sendEmailSettingsTextTemplateFile :: !(Path Abs File),
    sendEmailSettingsHTMLTemplateFile :: !(Path Abs File),
    sendEmailSettingsFromName :: !(Maybe Text),
    sendEmailSettingsFromAddress :: !Text,
    sendEmailSettingSMTPServer :: !Text,
    sendEmailSettingSMTPPort :: !(Maybe PortNumber),
    sendEmailSettingSMTPUsername :: !Text,
    sendEmailSettingSMTPPassword :: !Password
  }

instance HasParser SendEmailSettings where
  settingsParser = parseSendEmailSettings

{-# ANN parseSendEmailSettings ("NOCOVER" :: String) #-}
parseSendEmailSettings :: OptEnvConf.Parser SendEmailSettings
parseSendEmailSettings = do
  sendEmailSettingsToAddress <-
    setting
      [ help "The email address to send the application email to",
        reader str,
        argument,
        metavar "EMAIL_ADDRESS"
      ]
  let sub = subConfig_ "jobhunt" . subEnv_ "jobhunt"
  sendEmailSettingsToName <-
    optional $
      sub $
        setting
          [ help "The name of the 'to' email account holder",
            reader str,
            option,
            long "name",
            short 'n',
            env "NAME",
            metavar "NAME"
          ]
  sendEmailSettingsCompany <-
    optional $
      sub $
        setting
          [ help "The name of the company you are applying to",
            reader str,
            option,
            long "company",
            short 'c',
            env "COMPANY",
            metavar "COMPANY"
          ]
  sendEmailSettingsUrl <-
    optional $
      sub $
        setting
          [ help "The url of the job ad",
            reader str,
            option,
            long "url",
            short 'u',
            env "URL",
            metavar "URL"
          ]
  let subEmail = sub . subAll "email"
  let subTemplate = subEmail . subAll "template"
  sendEmailSettingSubjectTemplateFile <-
    subTemplate $
      filePathSetting
        [ help "Template for the subject of the email",
          name "subject"
        ]
  sendEmailSettingsTextTemplateFile <-
    subTemplate $
      filePathSetting
        [ help "Template for the text version of the email",
          name "text"
        ]
  sendEmailSettingsHTMLTemplateFile <-
    subTemplate $
      filePathSetting
        [ help "Template for the HTML version of the email",
          name "html"
        ]
  let subFrom = subEmail . subAll "from"
  sendEmailSettingsFromName <-
    subFrom $
      optional $
        setting
          [ help "From name",
            reader str,
            name "name",
            metavar "NAME"
          ]
  sendEmailSettingsFromAddress <-
    subFrom $
      setting
        [ help "From address",
          reader str,
          name "address",
          metavar "EMAIL_ADDRESS"
        ]
  let subSmtp = subEmail . subAll "smtp"
  sendEmailSettingSMTPServer <-
    subSmtp $
      setting
        [ help "SMTP server domain",
          reader str,
          name "server",
          metavar "DOMAIN"
        ]
  sendEmailSettingSMTPPort <-
    subSmtp $
      optional $
        word16ToPortNumber
          <$> setting
            [ help "SMTP server port",
              reader auto,
              name "port",
              metavar "PORT"
            ]
  sendEmailSettingSMTPUsername <-
    subSmtp $
      setting
        [ help "SMTP server username",
          reader str,
          name "username",
          metavar "USERNAME"
        ]
  sendEmailSettingSMTPPassword <-
    subSmtp $
      mkPassword
        <$> choice
          [ mapIO readSecretTextFile $
              filePathSetting
                [ help "SMTP server password file",
                  name "password-file"
                ],
            setting
              [ help "SMTP server password",
                reader str,
                name "password",
                metavar "PASSWORD"
              ]
          ]
  pure SendEmailSettings {..}

data Settings = Settings
  { settingsLogLevel :: !LogLevel,
    settingsJobHuntDirectory :: !(Path Abs Dir),
    settingsGoal :: !(Maybe PropertyValue),
    settingsWaitingThreshold :: !(Maybe Time)
  }

instance HasParser Settings where
  settingsParser = parseSettings

{-# ANN parseSettings ("NOCOVER" :: String) #-}
parseSettings :: OptEnvConf.Parser Settings
parseSettings = do
  let sub = subConfig_ "jobhunt" . subEnv_ "jobhunt"
  settingsJobHuntDirectory <-
    mapIO
      ( \(ds, jhd) -> do
          pd <- resolveDirProjectsDir ds
          resolveDir pd $ fromMaybe "jobhunt" jhd
      )
      $ (,)
        <$> settingsParser
        <*> optional
          ( sub $
              setting
                [ help "The directory to put jobhunt projects in, relative to the projects dir",
                  reader str,
                  name "directory",
                  short 'd',
                  metavar "DIRECTORY_PATH"
                ]
          )
  settingsLogLevel <- sub settingsParser
  settingsGoal <-
    optional $
      setting
        [ help "The goal for initialised projects",
          reader $ eitherReader $ (left renderValidationChains . parsePropertyValue) . T.pack,
          name "goal",
          short 'g',
          metavar "PROPERTY_VALUE"
        ]
  settingsWaitingThreshold <-
    optional $
      sub $
        setting
          [ help "The waiting threshold initialised projects",
            reader $ eitherReader $ (left errorBundlePretty . parseTime) . T.pack,
            name "waiting-threshold",
            short 'w',
            metavar "TIME"
          ]
  pure Settings {..}

-- | Every 16-bit number is a port number.
word16ToPortNumber :: Word16 -> PortNumber
word16ToPortNumber = fromIntegral
