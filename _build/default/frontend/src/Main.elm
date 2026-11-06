module Main exposing (main)

import Browser
import Html exposing (..)
import Html.Attributes exposing (class)
import Html.Events exposing (onClick)


type alias Model =
    { count : Int }


type Msg
    = Increment


init : Model
init =
    { count = 0 }


update : Msg -> Model -> Model
update msg model =
    case msg of
        Increment ->
            { model | count = model.count + 1 }


view : Model -> Html Msg
view model =
    div [ class "flex min-h-screen items-center justify-center bg-background p-4 text-foreground" ]
        [ div [ class "w-full max-w-sm border border-border bg-card p-8 text-center text-card-foreground shadow-lg" ]
            [ h1 [ class "mb-4 text-3xl font-bold" ] [ text "Counter" ]
            , p [ class "mb-6 font-mono text-5xl text-muted-foreground" ] [ text (String.fromInt model.count) ]
            , button
                [ class "bg-primary px-5 py-2.5 font-semibold text-primary-foreground transition hover:brightness-90 focus-visible:outline-2 focus-visible:outline-ring"
                , onClick Increment
                ]
                [ text "Increment" ]
            ]
        ]


main : Program () Model Msg
main =
    Browser.sandbox
        { init = init
        , update = update
        , view = view
        }
