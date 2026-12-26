module HtmlId exposing
  ( HtmlId(..)
  , id
  , for
  , getElement
  )

import Browser.Dom
import Html
import Html.Attributes as Attributes
import Task exposing (Task)

type HtmlId
  = Foundation (Maybe Int)
  | FreeCell Int
  | Cascade Int (Maybe Int)
  | SetSeed
  | SetHighlightSeq
  | SetHighlightFoundation
  | SetAutomoveFoundation

idString : HtmlId -> String
idString htmlId =
  case htmlId of
    Foundation Nothing -> "fo"
    Foundation (Just i) -> "fo" ++ String.fromInt i
    FreeCell i -> "fc" ++ String.fromInt i
    Cascade i Nothing -> "c" ++ String.fromInt i
    Cascade i (Just c) -> "c" ++ String.fromInt i ++ "-" ++ String.fromInt c
    SetSeed -> "seed"
    SetHighlightSeq -> "highlightSeq"
    SetHighlightFoundation -> "highlightFoundation"
    SetAutomoveFoundation -> "automoveFoundation"

id : HtmlId -> Html.Attribute msg
id = Attributes.id << idString

for : HtmlId -> Html.Attribute msg
for = Attributes.for << idString

getElement : HtmlId -> Task Browser.Dom.Error Browser.Dom.Element
getElement = Browser.Dom.getElement << idString
