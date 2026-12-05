module Main exposing (..)

import Browser exposing (Document, UrlRequest(..))
import Browser.Events
import Browser.Navigation as Nav exposing (Key)
import Html exposing (..)
import Html.Attributes exposing (attribute, class, href, src)
import Http exposing (Error(..))
import Json.Decode as Decode exposing (Decoder)
import Process
import RemoteData exposing (RemoteData(..))
import Svg
import Svg.Attributes as SA
import Task
import Url exposing (Url)


type alias Flags =
    { cores : Int
    , memoryMb : Int
    , year : Int
    }


type alias Model =
    { key : Key
    , flags : Flags
    , user : RemoteData Http.Error User
    , repos : RemoteData Http.Error (List Repo)
    , step : Int
    }


type Msg
    = OnUrlChange Url
    | OnUrlRequest UrlRequest
    | GotUser (RemoteData Http.Error User)
    | GotRepos (RemoteData Http.Error (List Repo))
    | Tick
    | Skip


type alias User =
    { name : String
    , avatarUrl : String
    , bio : String
    , location : String
    , url : String
    , blogUrl : String
    }


type alias Repo =
    { name : String
    , description : Maybe String
    , hasPages : Bool
    , fork : Bool
    , stars : Int
    }


main : Program Flags Model Msg
main =
    Browser.application
        { init = init
        , update = update
        , view = view
        , onUrlChange = OnUrlChange
        , onUrlRequest = OnUrlRequest
        , subscriptions = subscriptions
        }


username : String
username =
    "Herteby"


init : Flags -> Url -> Key -> ( Model, Cmd Msg )
init flags _ key =
    ( { key = key
      , flags = flags
      , user = Loading
      , repos = Loading
      , step = 0
      }
    , Cmd.batch
        [ Http.get
            { url = "https://api.github.com/users/" ++ username
            , expect = Http.expectJson (RemoteData.fromResult >> GotUser) userDecoder
            }
        , Http.get
            { url = "https://api.github.com/users/" ++ username ++ "/repos?per_page=100"
            , expect = Http.expectJson (RemoteData.fromResult >> GotRepos) (Decode.list repoDecoder)
            }
        , tick
        ]
    )



-- BOOT SEQUENCE
--
-- `step` counts how many lines of the POST screen are visible. Once every line
-- is shown and both requests are done, we wait `bootDelay` more ticks and then
-- "boot" into the actual page.


postLength : Int
postLength =
    14


bootDelay : Int
bootDelay =
    6


tick : Cmd Msg
tick =
    Process.sleep 110 |> Task.perform (\_ -> Tick)


isLoaded : Model -> Bool
isLoaded model =
    RemoteData.isSuccess model.user && RemoteData.isSuccess model.repos


isFailed : Model -> Bool
isFailed model =
    RemoteData.isFailure model.user || RemoteData.isFailure model.repos


isBooted : Model -> Bool
isBooted model =
    isLoaded model && model.step >= postLength + bootDelay


subscriptions : Model -> Sub Msg
subscriptions model =
    if isBooted model then
        Sub.none

    else
        Sub.batch
            [ Browser.Events.onKeyDown (Decode.succeed Skip)
            , Browser.Events.onClick (Decode.succeed Skip)
            ]


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        OnUrlChange _ ->
            ( model, Cmd.none )

        OnUrlRequest (Internal url) ->
            ( model, Nav.load (Url.toString url) )

        OnUrlRequest (External url) ->
            ( model, Nav.load url )

        GotUser remoteData ->
            ( { model | user = remoteData }, Cmd.none )

        GotRepos remoteData ->
            ( { model | repos = remoteData }, Cmd.none )

        Tick ->
            let
                next =
                    { model | step = model.step + 1 }
            in
            if isBooted next || (isFailed next && next.step >= postLength) then
                ( next, Cmd.none )

            else if next.step >= postLength && not (isLoaded next) then
                -- hold on the last line until the requests finish
                ( model, tick )

            else
                ( next, tick )

        Skip ->
            ( { model | step = max model.step (postLength + bootDelay - 1) }, Cmd.none )



-- VIEW


view : Model -> Document Msg
view model =
    { title = "Simon Herteby"
    , body =
        [ case ( isBooted model, model.user, model.repos ) of
            ( True, Success user, Success repos ) ->
                viewPage user repos

            _ ->
                viewPost model
        ]
    }


viewPost : Model -> Html Msg
viewPost model =
    let
        f =
            model.flags

        repoStatus =
            case model.repos of
                Success repos ->
                    ok (String.fromInt (List.length repos) ++ " repositories")

                _ ->
                    status model.repos

        lines =
            [ div [ class "post-header" ]
                [ logo
                , div [ class "brand" ]
                    [ div [] [ text "Simon" ]
                    , div [] [ text "Herteby" ]
                    ]
                ]
            , line [ text ("Version 2.17.1254. Copyright (C) " ++ String.fromInt f.year ++ " Simon Herteby") ]
            , line [ text "HRTBY.GH.IO 12/05/2026" ]
            , line [ text "Press <DEL> or <F2> to enter setup." ]
            , blank
            , line [ text ("CPU: " ++ String.fromInt f.cores ++ " Logical Processor(s) Detected") ]
            , line [ text ("Total Memory: " ++ memory f.memoryMb) ]
            , blank
            , line [ text "USB Devices total: 1 KBD, 1 MOUSE, 0 MASS, 0 HUBs" ]
            , blank
            , line [ text "Detected Network Devices..." ]
            , line [ text "HTTPS PORT0: api.github.com/users/Herteby", status model.user ]
            , line [ text "HTTPS PORT1: api.github.com/users/Herteby/repos", repoStatus ]
            , blank
            , if isFailed model then
                line [ span [ class "red" ] [ text "Boot failure. Press F5 to retry." ] ]

              else if isLoaded model then
                line [ text "Booting from GITHUB PAGES...", cursor ]

              else
                line [ text "Waiting for network...", cursor ]
            ]
    in
    div [ class "post" ] (List.take (model.step + 1) lines)


memory : Int -> String
memory mb =
    if mb > 0 then
        String.fromInt mb ++ "MB (DDR4-2133)"

    else
        "640KB (ought to be enough for anybody)"


status : RemoteData Http.Error a -> Html msg
status remoteData =
    case remoteData of
        Success _ ->
            ok ""

        Failure error ->
            span [ class "red" ] [ text (", " ++ errorText error) ]

        _ ->
            span [ class "dots" ] [ text ", ..." ]


ok : String -> Html msg
ok extra =
    span []
        [ text ", "
        , span [ class "bright" ] [ text "OK" ]
        , text
            (if extra == "" then
                ""

             else
                " (" ++ extra ++ ")"
            )
        ]


line : List (Html msg) -> Html msg
line =
    div [ class "line" ]


blank : Html msg
blank =
    div [ class "line" ] [ text "\u{00A0}" ]


cursor : Html msg
cursor =
    span [ class "cursor" ] [ text "_" ]


{-| A pixel-art stepped pyramid, drawn on a 1px grid so it scales with the page.
-}
logo : Html msg
logo =
    let
        rows =
            9

        bar i =
            let
                y =
                    i * 4

                inset =
                    (rows - 1 - i) * 6
            in
            [ Svg.rect
                [ SA.x (String.fromInt inset)
                , SA.y (String.fromInt y)
                , SA.width (String.fromInt (108 - 2 * inset))
                , SA.height "3"
                , SA.fill "#AA0000"
                ]
                []
            ]

        cutout =
            -- a smaller black pyramid cut out of the bottom half
            List.range 1 4
                |> List.map
                    (\i ->
                        Svg.rect
                            [ SA.x (String.fromInt (54 - i * 6))
                            , SA.y (String.fromInt ((i + 4) * 4))
                            , SA.width (String.fromInt (i * 12))
                            , SA.height "3"
                            , SA.fill "#000"
                            ]
                            []
                    )
    in
    Svg.svg
        [ SA.class "logo"
        , SA.width "108"
        , SA.height (String.fromInt (rows * 4 - 1))
        , SA.viewBox ("0 0 108 " ++ String.fromInt (rows * 4 - 1))
        , SA.shapeRendering "crispEdges"
        ]
        (List.concatMap bar (List.range 0 (rows - 1)) ++ cutout)


viewPage : User -> List Repo -> Html Msg
viewPage user repos =
    let
        ( withPages, other ) =
            repos
                |> List.filter (not << .fork)
                |> List.sortBy (negate << .stars)
                |> List.partition .hasPages
    in
    divClass "page"
        [ div [ class "prompt" ] [ text "C:\\HERTEBY>TYPE README.TXT" ]
        , divClass "profile"
            [ img [ src (user.avatarUrl ++ "&s=96"), class "avatar" ] []
            , divClass "stuff"
                [ a [ href user.url ] [ h1 [] [ text user.name ] ]
                , div [] [ text user.bio ]
                , div [] [ text user.location ]
                ]
            ]
        , viewRepos "Pages" (\repo -> "https://" ++ user.blogUrl ++ "/" ++ repo.name) withPages
        , viewRepos "Repos" (\repo -> user.url ++ "/" ++ repo.name) other
        , div [ class "prompt" ] [ text "C:\\HERTEBY>", cursor ]
        ]


viewRepos : String -> (Repo -> String) -> List Repo -> Html msg
viewRepos title toUrl repos =
    divClass "repos"
        (div []
            [ h2 [] [ text title ]
            , div [ class "rule", attribute "aria-hidden" "true" ] [ text (String.repeat (String.length title) "═") ]
            ]
            :: List.map
                (\repo ->
                    divClass "repo"
                        [ h3 [ class "repoName" ] [ a [ href (toUrl repo) ] [ text repo.name ] ]
                        , case repo.description of
                            Just description ->
                                div [ class "description" ] [ text description ]

                            Nothing ->
                                none
                        ]
                )
                repos
        )


divClass : String -> List (Html msg) -> Html msg
divClass className =
    div [ class className ]


none : Html msg
none =
    text ""


errorText : Http.Error -> String
errorText error =
    case error of
        BadUrl string ->
            "BAD URL: " ++ string

        Timeout ->
            "TIMEOUT"

        NetworkError ->
            "NETWORK ERROR"

        BadStatus int ->
            "ERROR " ++ String.fromInt int

        BadBody _ ->
            "BAD RESPONSE"


userDecoder : Decoder User
userDecoder =
    Decode.map6 User
        (Decode.field "name" Decode.string)
        (Decode.field "avatar_url" Decode.string)
        (Decode.field "bio" Decode.string)
        (Decode.field "location" Decode.string)
        (Decode.field "html_url" Decode.string)
        (Decode.field "blog" Decode.string)


repoDecoder : Decoder Repo
repoDecoder =
    Decode.map5 Repo
        (Decode.field "name" Decode.string)
        (Decode.field "description" (Decode.nullable Decode.string))
        (Decode.field "has_pages" Decode.bool)
        (Decode.field "fork" Decode.bool)
        (Decode.field "stargazers_count" Decode.int)
