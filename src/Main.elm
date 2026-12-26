module Main exposing (..)

import Array exposing (Array)
import Browser
import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events

import Drag
import HtmlId
import Model exposing (Model, Msg, Card, Suit(..))

nbsp : String
nbsp = "\u{00A0}"

viewSuit : Suit -> Html msg
viewSuit suit =
  let
    (className, text) =
      case suit of
        Spades -> ("spades", "♠")
        Hearts -> ("hearts", "♥")
        Diamonds -> ("diamonds", "♦")
        Clubs -> ("clubs", "♣")
  in
  Html.span [ Attributes.class className ] [ Html.text text ]

rankText : Int -> String
rankText i = case i of
  11 -> "J"
  12 -> "Q"
  13 -> "K"
  1 -> "A"
  0 -> nbsp
  _ -> String.fromInt i

embedDragAttrs : List (Html.Attribute Model.DragMsg) -> List (Html.Attribute Msg)
embedDragAttrs = List.map (Attributes.map (List.singleton << Model.Drag))

view : Model -> Browser.Document Msg
view model =
  let
    playing = Model.playing model
    table = Maybe.map .now playing |> Maybe.withDefault Model.emptyTable
    solvedBefore seed =
      Maybe.map (\firstUnsolved -> seed < firstUnsolved) model.firstUnsolved
      |> Maybe.withDefault False
    { foundations, freeCells, cascades } = table
    targetAttrs loc =
      [ if Drag.over model.drag == Just loc
        then [ Attributes.class "hovered" ]
        else []
      , embedDragAttrs (Drag.targetAttributes loc)
      ] |> List.concat
    sourceAttrs src =
      let
        thisIsHeld =
          case (src, Drag.held model.drag) of
            (Model.FromCascade i pos, Just (Model.FromCascade j c)) ->
              i == j && pos <= c
            (otherSrc, Just otherHeld) ->
              otherSrc == otherHeld
            _ -> False
      in
      [ case src of
          Model.FromCascade _ ourPos ->
            if model.highlightSeq && ourPos > 1
            then [ Attributes.class "source" ]
            else []
          _ -> []
      , embedDragAttrs (Drag.sourceAttributes src model.drag)
      , if thisIsHeld then [ Attributes.class "ghost" ] else []
      ] |> List.concat
    viewCard { id, source, target, highlightFoundation, attrs, card } =
      let
        applyHighlight =
          if model.highlightFoundation && highlightFoundation
          then
            case card of
              Nothing -> []
              Just c ->
                let
                  acceptsMe t = t.suit == c.suit && t.rank == c.rank - 1
                in
                if Array.isEmpty (Array.filter acceptsMe table.foundations)
                then []
                else [ Attributes.class "canFoundation" ]
          else []
        contents =
          case card of
            Nothing ->
              [ Html.text nbsp ]
            Just { rank, suit } ->
              [ Html.text (rankText rank), viewSuit suit ]
        ids = Maybe.map (List.singleton << HtmlId.id) id |> Maybe.withDefault []
        sAttrs = Maybe.map sourceAttrs source |> Maybe.withDefault []
        tAttrs = Maybe.map targetAttrs target |> Maybe.withDefault []
      in
      Html.span
        (Attributes.class "card" :: ids ++ sAttrs ++ tAttrs ++ applyHighlight ++ attrs)
        contents
    defaultCard =
      { id = Nothing
      , source = Nothing
      , target = Nothing
      , highlightFoundation = True
      , attrs = []
      , card = Nothing
      }
    viewFoundation i c =
      -- each stack is not a target, because the whole foundation area is
      viewCard
        { defaultCard
        | source = if c.rank > 0 then Just (Model.FromFoundation i) else Nothing
        , highlightFoundation = False
        , card = Just c
        }
    viewFreeCell i fc =
      let
        isTarget =
          case Drag.held model.drag of
            Nothing -> False
            Just (Model.FromCascade _ count) -> count == 1
            Just _ -> True
      in
      viewCard
        { defaultCard
        | id = Just (HtmlId.FreeCell i)
        , source = Maybe.map (always (Model.FromFreeCell i)) fc
        , target = if isTarget then Just (Model.ToFreeCell i) else Nothing
        , card = fc
        }
    cardsFromSource =
      case Drag.held model.drag of
        Nothing -> []
        Just held -> Model.cardsFromSource table held
    ghostCard c =
      viewCard
        { defaultCard
        | attrs = [ Attributes.class "ghost" ]
        , card = Just c
        }
    viewCascade i cascade =
      let
        dropLoc = Model.ToCascade i
        moveable = Model.initialSequenceLength cascade
        isHeld =
          case Drag.held model.drag of
            Just (Model.FromCascade j _) -> i == j
            _ -> False
        ghostCards =
          case Drag.over model.drag of
            Just (Model.ToCascade j) ->
              if not isHeld && i == j
              then List.map ghostCard cardsFromSource
              else []
            _ -> []
        cascadeCard j c =
          viewCard
            { defaultCard
            | source = if j < moveable then Just (Model.FromCascade i (j + 1)) else Nothing
            , card = Just c
            }
        cascadeWithGhosts = ghostCards ++ List.indexedMap cascadeCard cascade
        cascadeOrSlot =
          if List.isEmpty cascadeWithGhosts
          then [ viewCard defaultCard ]
          else cascadeWithGhosts
      in
      Html.div
        (Attributes.class "cascade"
          :: HtmlId.id (Model.dropId dropLoc)
          :: targetAttrs dropLoc)
        (List.reverse cascadeOrSlot)
    checkbox id isChecked onCheck text =
      Html.label
        [ HtmlId.for id ]
        [ Html.input
            [ Attributes.type_ "checkbox"
            , HtmlId.id id
            , Attributes.checked isChecked
            , Events.onCheck onCheck
            ]
            []
        , Html.text text
        ]
  in
  { title = "FreeCell"
  , body =
      [ let
          attrs =
            [ Attributes.class "foundations"
            , HtmlId.id (HtmlId.Foundation Nothing)
            ] ++ targetAttrs Model.ToFoundation
        in
        Html.div attrs
          (Array.toList foundations |> List.indexedMap viewFoundation)
      , Html.div
          [ Attributes.class "freeCells" ]
          (Array.toList freeCells |> List.indexedMap viewFreeCell)
      , Html.div
          [ Attributes.class "cascades" ]
          (List.indexedMap viewCascade (Array.toList cascades))
      , Html.hr [] []
      , case playing of
          Nothing ->
            Html.p
              []
              [ Html.text
                  ("I haven't dealt a game, because I couldn't read the"
                    ++ " progress I'd stored (below). Tell me which game you'd"
                    ++ " got to and I'll start remembering again from there.")
              ]
          Just current ->
            Html.p
              []
              [ Html.text ("game " ++ String.fromInt current.seed)
              , if Model.isWon table
                then Html.strong [] [ Html.text " — complete" ]
                else if solvedBefore current.seed
                  then Html.text " (solved before)"
                  else Html.text ""
              ]
      , Html.div
          []
          [ Html.button
              [ Events.onClick [Model.RequestNewGame] ]
              [ Html.text "new game" ]
          , Html.button
              [ Events.onClick [Model.Restart] ]
              [ Html.text "restart" ]
          , Html.button
              [ Events.onClick [Model.Undo] ]
              [ Html.text "undo" ]
          ]
      , Html.form
          [ Events.onSubmit [Model.RequestNewGame] ]
          [ Html.label
              [ HtmlId.for HtmlId.SetSeed ]
              [ Html.text "game:" ]
          , Html.input
              [ HtmlId.id HtmlId.SetSeed
              , Attributes.type_ "text"
              , Attributes.attribute "inputmode" "numeric"
              , Attributes.value model.seedInput
              , Events.onInput (List.singleton << Model.SetSeedInput)
              ]
              []
          ]
      , Html.p
          []
          [ Html.text "highlight:"
          , Html.ul []
              [ Html.li []
                  [ checkbox
                      HtmlId.SetHighlightSeq
                      model.highlightSeq
                      (List.singleton << Model.SetHighlightSeq)
                      "sequences"
                  ]
              , Html.li []
                  [ checkbox
                      HtmlId.SetHighlightFoundation
                      model.highlightFoundation
                      (List.singleton << Model.SetHighlightFoundation)
                      "next foundation"
                  ]
              ]
          , Html.text "automove:"
          , Html.ul []
              [ Html.li []
                  [ checkbox
                      HtmlId.SetAutomoveFoundation
                      model.autoMove.lowFoundation
                      (List.singleton << Model.SetAutoMoveFoundation)
                      "low foundation"
                  ]
              ]
          ]
      , Html.ul
          [ Attributes.class "errors" ]
          (List.map (Html.li [] << List.singleton << Html.text) model.errors)
      ]
  }


main = Browser.document
  { init = Model.init
  , view = view
  , update = Model.update
  , subscriptions = \model -> Sub.none
  }
