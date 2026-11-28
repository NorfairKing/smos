{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -fno-warn-unused-pattern-binds #-}

module Smos.Docs.Site.Handler.Keybindings
  ( getSmosKeybindingsR,
  )
where

import Smos.Default
import Smos.Docs.Site.Foundation
import Smos.Types

getSmosKeybindingsR :: Handler Html
getSmosKeybindingsR = do
  -- Just to force a compilation error if we forget to add new bindings here.
  let KeyMap _ _ _ _ _ = undefined
  let FileKeyMap _ _ _ _ _ _ _ _ _ _ = undefined
  let BrowserKeyMap _ _ _ _ _ = undefined
  let ReportsKeyMap _ _ _ _ _ _ _ = undefined
  let NextActionReportKeyMap _ _ _ = undefined
  let WaitingReportKeyMap _ _ _ = undefined
  let OngoingReportKeyMap _ _ _ = undefined
  let TimestampsReportKeyMap _ _ _ = undefined
  let StuckReportKeyMap _ _ = undefined
  let HelpKeyMap _ _ _ = undefined
  defaultLayout $ do
    setSmosTitle "Default Keybindings"
    setDescriptionIdemp "The default keybindings for the Smos TUI"
    $(widgetFile "smos-keybindings")

keyMapTable :: KeyMappings -> Widget
keyMapTable = keyHelpCursorsTable . makeKeyHelpCursors

keyHelpCursorsTable :: [KeyHelpCursor] -> Widget
keyHelpCursorsTable khs =
  let ws = map keyHelpCursorRow khs
   in [whamlet|
    <table .is-bordered .is-striped .is-fullwidth>
      <colgroup>
        <col span="1" style="width: 15%;">
        <col span="1" style="width: 15%;">
        <col span="1" style="width: 70%;">
      <thead>
        <tr>
          <th>
            Key combination
          <th>
            Action name
          <th>
            Description
      <tbody>
        $forall w <- ws
          ^{w}
  |]

keyHelpCursorRow :: KeyHelpCursor -> Widget
keyHelpCursorRow KeyHelpCursor {..} =
  let actionName = actionNameText keyHelpCursorName
   in [whamlet|
    <tr>
      <td>
        $forall kc <- keyHelpCursorKeyBinding
          <code>
            #{renderKeyCombination kc}
      <td>
        <a name=#{actionName} href="##{actionName}">
          <code>
            #{actionName}
      <td>
        #{keyHelpCursorDescription}

  |]
