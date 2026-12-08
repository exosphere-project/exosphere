port module Ports exposing
    ( changeThemePreference
    , copyLink
    , instantiateClipboardJs
    , logout
    , openNewWindow
    , pushUrlAndTitleToMatomo
    , receiveLinkCopy
    , receiveWebLock
    , releaseWebLock
    , requestWebLock
    , setFavicon
    , setStorage
    , updateNetworkConnectivity
    )

import Json.Encode as Encode


port changeThemePreference : (Encode.Value -> msg) -> Sub msg


{-| Port for receiving offline/online events from the browser.

    ref. https://developer.mozilla.org/en-US/docs/Web/API/Window/offline_event

-}
port updateNetworkConnectivity : (Bool -> msg) -> Sub msg


port openNewWindow : String -> Cmd msg


port setStorage : Encode.Value -> Cmd msg


port instantiateClipboardJs : () -> Cmd msg


{-| Write a link to the clipboard, percent-encoded by the browser's URL parser, which encodes characters
such as quotes, angle brackets & accented letters that `Route.toUrl` leaves as they are.
`receiveLinkCopy` reports whether the browser wrote it, so a page confirms only a copy that happened.
-}
port copyLink : String -> Cmd msg


{-| The outcome of `copyLink`: the link as the app sent it, the text written to the clipboard (or that
would have been), & whether the browser confirmed the write.
-}
port receiveLinkCopy : ({ requested : String, text : String, copied : Bool } -> msg) -> Sub msg


port logout : () -> Cmd msg


port setFavicon : String -> Cmd msg


port pushUrlAndTitleToMatomo : { newUrl : String, pageTitle : String } -> Cmd msg


{-| Request a web lock to synchronise resource access.
-}
port requestWebLock : String -> Cmd msg


{-| Notification of whether a web lock has been granted.
-}
port receiveWebLock : (( String, Bool ) -> msg) -> Sub msg


{-| Release a previously acquired web lock.
-}
port releaseWebLock : String -> Cmd msg
