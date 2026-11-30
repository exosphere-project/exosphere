module State.Subscriptions exposing (subscriptions)

import Browser.Events
import Page.ServerCreate
import Ports exposing (changeThemePreference, receiveLinkCopy, receiveWebLock, updateNetworkConnectivity)
import Set
import Style.Theme exposing (decodeThemePreference)
import Style.Types as ST
import Style.Widgets.Popover.Popover exposing (toggleIfTargetIsOutside)
import Time
import Types.Error exposing (AppError)
import Types.OuterModel exposing (OuterModel)
import Types.OuterMsg exposing (OuterMsg(..))
import Types.SharedMsg exposing (SharedMsg(..))


subscriptions : Result AppError OuterModel -> Sub OuterMsg
subscriptions result =
    case result of
        Err _ ->
            Sub.none

        Ok model ->
            subscriptionsValid model


subscriptionsValid : OuterModel -> Sub OuterMsg
subscriptionsValid outerModel =
    Sub.batch
        ([ Time.every (5 * 1000) (\x -> SharedMsg <| Tick 5 x)
         , Time.every (10 * 1000) (\x -> SharedMsg <| Tick 10 x)
         , Time.every (60 * 1000) (\x -> SharedMsg <| Tick 60 x)
         , Time.every (300 * 1000) (\x -> SharedMsg <| Tick 300 x)
         , Time.every (300 * 1000) (\_ -> SharedMsg <| RequestBanners)
         , Time.every (3600 * 1000) (\_ -> SharedMsg <| RequestAppVersion)
         , Browser.Events.onResize (\x y -> SharedMsg <| MsgChangeWindowSize x y)
         , Browser.Events.onVisibilityChange (\visibility -> SharedMsg <| VisibilityChanged visibility)
         , changeThemePreference (decodeThemePreference >> sendThemeUpdate)
         , updateNetworkConnectivity (\online -> SharedMsg (NetworkConnection online))
         , receiveWebLock (\result -> SharedMsg (ReceiveWebLock result))
         , receiveLinkCopy (\linkCopy -> ServerCreateMsg (Page.ServerCreate.GotLinkCopy linkCopy))
         ]
            -- Close popovers if clicked outside. Based on: https://dev.to/margaretkrutikova/elm-dom-node-decoder-to-detect-click-outside-3ioh
            ++ List.map
                (\popoverId ->
                    Browser.Events.onMouseDown
                        (toggleIfTargetIsOutside popoverId
                            (\popoverId_ -> SharedMsg <| TogglePopover popoverId_)
                        )
                )
                (Set.toList outerModel.sharedModel.viewContext.showPopovers)
        )


sendThemeUpdate : Maybe ST.Theme -> OuterMsg
sendThemeUpdate update =
    case update of
        Just theme ->
            SharedMsg (ChangeSystemThemePreference theme)

        Nothing ->
            SharedMsg NoOp
