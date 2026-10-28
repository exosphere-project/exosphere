module State.Navigation exposing (Navigation(..), classify, confirmKeypairUpload, keypairUploadReturn, viewStateToRoute)

import OpenStack.Types as OSTypes
import Page.ServerCreate
import Page.ServerList
import Route
import State.LoginChain
import Types.HelperTypes as HelperTypes
import Types.View exposing (NonProjectViewConstructor(..), ProjectViewConstructor(..), ViewState(..))


type Navigation
    = SamePage
    | NewPage
    | NewPageAbandoningCredentialFileChain


classify : { credentialFileLoginChainIsActive : Bool } -> ViewState -> Route.Route -> Navigation
classify { credentialFileLoginChainIsActive } viewState route =
    if
        credentialFileLoginChainIsActive
            && State.LoginChain.shouldAbandon (isSelectingRegions viewState) (selectsRegions route)
    then
        NewPageAbandoningCredentialFileChain

    else if viewStateToRoute viewState == Just route then
        SamePage

    else
        NewPage


{-| The route describing what the current page holds, for the pages that mirror changes to that state
into their URL with `Route.replaceUrl`, which fires `onUrlChange` even for a URL it just set.
Recognising that echo spares the page a rebuild and a refetch, and keeps whatever it holds outside the
URL, such as the server list's row selection. The URL can lag this route, as the create instance form
writes it only once changes pause.

A page belongs here only if its route survives `Route.toUrl` then `Route.fromUrl` unchanged, or its
own echo would not be recognised. Every other page returns `Nothing` and is rebuilt on any URL
change, including the start-up placeholder view that `State.Init` navigates away from.

-}
viewStateToRoute : ViewState -> Maybe Route.Route
viewStateToRoute viewState =
    case viewState of
        NonProjectView (MessageLog model) ->
            Just (Route.MessageLog model.showDebugMsgs)

        NonProjectView _ ->
            Nothing

        ProjectView projectIdentifier projectViewConstructor ->
            Maybe.map (Route.ProjectRoute projectIdentifier) <|
                case projectViewConstructor of
                    FloatingIpAssign model ->
                        Just (Route.FloatingIpAssign model.ipUuid model.serverUuid)

                    ServerCreate model ->
                        Just (Route.ServerCreate (Page.ServerCreate.routeParams model))

                    ServerCreateImage model ->
                        Just (Route.ServerCreateImage model.serverUuid (Just model.imageName))

                    ServerList model ->
                        Just (Route.ServerList (Page.ServerList.listQuery model))

                    VolumeAttach model ->
                        Just (Route.VolumeAttach model.maybeServerUuid model.maybeVolumeUuid)

                    _ ->
                        Nothing


{-| The create instance form to go back to once an SSH key is uploaded, with the new key chosen: the
form the upload page was opened from, if the user is still on that page in the key's project.
`Nothing` once the user has moved on, so the upload does not pull them back.
-}
keypairUploadReturn : ViewState -> HelperTypes.ProjectIdentifier -> OSTypes.KeypairName -> Maybe Route.Route
keypairUploadReturn viewState projectIdentifier keypairName =
    case viewState of
        ProjectView viewProjectIdentifier (KeypairCreate { returnTo }) ->
            if viewProjectIdentifier == projectIdentifier then
                returnTo
                    |> Maybe.map (Page.ServerCreate.routeParamsWithKeypair keypairName >> Route.ServerCreate >> Route.ProjectRoute projectIdentifier)

            else
                Nothing

        _ ->
            Nothing


{-| The create instance form built for `keypairUploadReturn`'s route, confirming the uploaded key. The
confirmation lives outside the URL, so the form keeps it through that route's echo and drops it on reload.
-}
confirmKeypairUpload : OSTypes.KeypairName -> ViewState -> ViewState
confirmKeypairUpload keypairName viewState =
    case viewState of
        ProjectView projectIdentifier (ServerCreate model) ->
            ProjectView projectIdentifier (ServerCreate { model | uploadedKeypairName = Just keypairName })

        _ ->
            viewState


isSelectingRegions : ViewState -> Bool
isSelectingRegions viewState =
    case viewState of
        NonProjectView (SelectProjectRegions _) ->
            True

        _ ->
            False


selectsRegions : Route.Route -> Bool
selectsRegions route =
    case route of
        Route.SelectProjectRegions _ _ ->
            True

        _ ->
            False
