module View.Posts exposing (..)

import Html exposing (Html, div, text, a, input, option, select, table, tbody, thead, tr, th, td)
import Html.Attributes exposing (href, id, class, selected, value, type_, checked)
import Html.Events exposing (onInput, onCheck)
import Model exposing (Msg(..))
import Model.Post exposing (Post)
import Model.PostsConfig exposing (Change(..), PostsConfig, SortBy(..), filterPosts, sortFromString, sortOptions, sortToCompareFn, sortToString)
import Time
import Util.Time


{-| Show posts as a HTML [table](https://developer.mozilla.org/en-US/docs/Web/HTML/Element/table)

Relevant local functions:

  - Util.Time.formatDate
  - Util.Time.formatTime
  - Util.Time.formatDuration (once implemented)
  - Util.Time.durationBetween (once implemented)

Relevant library functions:

  - [Html.table](https://package.elm-lang.org/packages/elm/html/latest/Html#table)
  - [Html.tr](https://package.elm-lang.org/packages/elm/html/latest/Html#tr)
  - [Html.th](https://package.elm-lang.org/packages/elm/html/latest/Html#th)
  - [Html.td](https://package.elm-lang.org/packages/elm/html/latest/Html#td)

-}
postTable : PostsConfig -> Time.Posix -> List Post -> Html Msg
postTable config now posts =
    let
        visible =
            filterPosts config posts

        header =
            thead []
                [ tr []
                    [ th [] [ text "Score" ]
                    , th [] [ text "Title" ]
                    , th [] [ text "Type" ]
                    , th [] [ text "Posted" ]
                    , th [] [ text "Link" ]
                    ]
                ]

        rowFor post =
            let
                formattedTime =
                    Util.Time.formatTime Time.utc post.time

                maybeDuration =
                    Util.Time.durationBetween post.time now
                        |> Maybe.map Util.Time.formatDuration

                timeText =
                    case maybeDuration of
                        Nothing ->
                            formattedTime

                        Just dur ->
                            formattedTime ++ " (" ++ dur ++ ")"

                urlCell =
                    case post.url of
                        Nothing ->
                            td [ class "post-url" ] [ text "-" ]

                        Just u ->
                            td [ class "post-url" ] [ a [ href u ] [ text u ] ]
            in
            tr []
                [ td [ class "post-score" ] [ text (String.fromInt post.score) ]
                , td [ class "post-title" ] [ text post.title ]
                , td [ class "post-type" ] [ text post.type_ ]
                , td [ class "post-time" ] [ text timeText ]
                , urlCell
                ]
    in
    table [] 
      [ header
        , tbody [] (List.map rowFor visible)
        ]


{-| Show the configuration options for the posts table

Relevant functions:

  - [Html.select](https://package.elm-lang.org/packages/elm/html/latest/Html#select)
  - [Html.option](https://package.elm-lang.org/packages/elm/html/latest/Html#option)
  - [Html.input](https://package.elm-lang.org/packages/elm/html/latest/Html#input)
  - [Html.Attributes.type\_](https://package.elm-lang.org/packages/elm/html/latest/Html-Attributes#type_)
  - [Html.Attributes.checked](https://package.elm-lang.org/packages/elm/html/latest/Html-Attributes#checked)
  - [Html.Attributes.selected](https://package.elm-lang.org/packages/elm/html/latest/Html-Attributes#selected)
  - [Html.Events.onCheck](https://package.elm-lang.org/packages/elm/html/latest/Html-Events#onCheck)
  - [Html.Events.onInput](https://package.elm-lang.org/packages/elm/html/latest/Html-Events#onInput)

-}
postsConfigView : PostsConfig -> Html Msg
postsConfigView config =
    let
        postsPerPageOptions =
            [ 10, 25, 50 ]

        postsSelect =
            select [ id "select-posts-per-page", onInput (\s -> ConfigChanged (ChangePostsToShow (String.toInt s |> Maybe.withDefault config.postsToShow))) ]
                (List.map
                    (\n ->
                        option [ value (String.fromInt n), selected (n == config.postsToShow) ] [ text (String.fromInt n) ]
                    )
                    postsPerPageOptions
                )

        sortSelect =
            select [ id "select-sort-by", onInput (\s -> ConfigChanged (ChangeSortBy (Maybe.withDefault None (sortFromString s)))) ]
                (List.map
                    (\srt ->
                        let s = sortToString srt
                        in
                        option [ value s, selected (srt == config.sortBy) ] [ text s ]
                    )
                    sortOptions
                )

        showJobsCheckbox =
            input [ id "checkbox-show-job-posts", type_ "checkbox", checked config.showJobs, onCheck (\b -> ConfigChanged (ChangeShowJobs b)) ] []

        showTextOnlyCheckbox =
            input [ id "checkbox-show-text-only-posts", type_ "checkbox", checked config.showTextOnly, onCheck (\b -> ConfigChanged (ChangeShowTextOnly b)) ] []
    in
    div []
        [ div [] [ text "Posts per page: ", postsSelect ]
        , div [] [ text "Sort by: ", sortSelect ]
        , div [] [ text "Show job posts: ", showJobsCheckbox ]
        , div [] [ text "Show text-only posts (no url): ", showTextOnlyCheckbox ]
        ]
