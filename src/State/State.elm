module State.State exposing (update)

import Browser
import Browser.Events
import Browser.Navigation
import Dict
import File
import File.Download
import Helpers.ExoSetupStatus
import Helpers.GetterSetters as GetterSetters
import Helpers.Helpers as Helpers
import Helpers.RemoteDataPlusPlus as RDPP
import Helpers.ServerActionRequestQueue exposing (marshalServerActionRequestQueue)
import Helpers.ServerResourceUsage
import Helpers.StatusPage
import Helpers.String exposing (indefiniteArticle, pluralize, toTitleCase)
import Helpers.UnifiedLimits
import Helpers.Url
import Helpers.WebLock
import Http
import Json.Decode as Decode
import Json.Encode
import List.Extra
import LocalStorage.LocalStorage as LocalStorage
import Maybe
import OpenStack.DnsRecordSet
import OpenStack.Error
import OpenStack.ObjectStorage
import OpenStack.ServerActions as ServerActions exposing (ServerAction(..))
import OpenStack.ServerPassword as OSServerPassword
import OpenStack.ServerTags as OSServerTags
import OpenStack.ServerVolumes as OSSvrVols
import OpenStack.Shares as OSShares
import OpenStack.Types as OSTypes
import OpenStack.Volumes as OSVolumes
import Orchestration.GoalServer as GoalServer
import Orchestration.Orchestration as Orchestration
import Page.Credentials
import Page.FloatingIpAssign
import Page.FloatingIpCreate
import Page.FloatingIpList
import Page.GetSupport
import Page.HelpAbout
import Page.Home
import Page.ImageList
import Page.InstanceSourcePicker
import Page.KeypairCreate
import Page.KeypairList
import Page.LoginOpenstack
import Page.LoginPicker
import Page.MessageLog
import Page.ObjectStorageContainerCreate
import Page.ObjectStorageContainerDetail
import Page.ObjectStorageList
import Page.ProjectOverview
import Page.SecurityGroupDetail
import Page.SecurityGroupForm
import Page.SecurityGroupList
import Page.SelectProjectRegions
import Page.SelectProjects
import Page.ServerConsoleLog
import Page.ServerCreate
import Page.ServerCreateImage
import Page.ServerDetail
import Page.ServerList
import Page.ServerResize
import Page.ServerSecurityGroups
import Page.Settings
import Page.ShareCreate
import Page.ShareDetail
import Page.ShareList
import Page.VolumeAttach
import Page.VolumeCreate
import Page.VolumeDetail
import Page.VolumeList
import Page.VolumeMountInstructions
import Ports
import Rest.ApiModelHelpers as ApiModelHelpers
import Rest.Banner exposing (receiveBanners, requestBanners)
import Rest.Designate
import Rest.Glance
import Rest.Keystone
import Rest.Neutron
import Rest.Nova
import Rest.Swift
import Route
import Set
import State.Auth
import State.Error
import State.LoginChain
import State.Navigation
import State.ViewState as ViewStateHelpers
import Style.Widgets.NumericTextInput.NumericTextInput
import Style.Widgets.Toast as Toast
import Task
import Time
import Types.Banner exposing (bannerId)
import Types.Error as Error exposing (AppError, ErrorContext, ErrorLevel(..), HttpErrorWithBody)
import Types.Guacamole as GuacTypes
import Types.HelperTypes as HelperTypes exposing (UnscopedProviderProject)
import Types.Interactivity as Interactivity exposing (InteractionLevel(..))
import Types.OuterModel exposing (OuterModel)
import Types.OuterMsg exposing (OuterMsg(..))
import Types.Project exposing (Endpoints, Project, ProjectSecret(..))
import Types.SecurityGroupActions as SecurityGroupActions
import Types.Server as Server exposing (ExoSetupStatus(..), NewServerNetworkOptions(..), Server, ServerFromExoProps, ServerOrigin(..), currentExoServerVersion, shouldRefreshQuotaOnTargetStatus)
import Types.ServerActionRequestQueue as ServerActionRequestQueue
import Types.ServerResourceUsage
import Types.ServerVolumeActions as ServerVolumeActions
import Types.SharedModel exposing (SharedModel)
import Types.SharedMsg exposing (ProjectSpecificMsgConstructor(..), ServerSpecificMsgConstructor(..), SharedMsg(..), TickInterval)
import Types.View
    exposing
        ( LoginView(..)
        , NonProjectViewConstructor(..)
        , ProjectViewConstructor(..)
        , ViewState(..)
        )
import Types.Workflow
    exposing
        ( CustomWorkflow
        , CustomWorkflowTokenRDPP
        , ServerCustomWorkflowStatus(..)
        )
import UUID
import Url
import View.Helpers exposing (toExoPalette)


update : OuterMsg -> Result AppError OuterModel -> ( Result AppError OuterModel, Cmd OuterMsg )
update msg result =
    case result of
        Err appError ->
            ( Err appError, Cmd.none )

        Ok model ->
            let
                ( newModel, nextMsg ) =
                    updateValid msg model
            in
            ( Ok newModel, nextMsg )


updateValid : OuterMsg -> OuterModel -> ( OuterModel, Cmd OuterMsg )
updateValid msg outerModel =
    {- We want to `setStorage` on every update. This function adds the setStorage
       command for every step of the update function.
    -}
    -- TODO: Set storage after diff instead of on every update.
    let
        ( newOuterModel, cmds ) =
            updateUnderlying msg outerModel

        orchestrationTimeCmd =
            -- Each trip through the runtime, we get the time and feed it to orchestration module
            case msg of
                SharedMsg (DoOrchestration _) ->
                    Cmd.none

                SharedMsg (Tick _ _) ->
                    Cmd.none

                _ ->
                    Task.perform (\posix -> SharedMsg <| DoOrchestration posix) Time.now
    in
    ( newOuterModel
    , Cmd.batch
        [ Ports.setStorage (LocalStorage.generateStoredState newOuterModel.sharedModel)
        , orchestrationTimeCmd
        , cmds
        ]
    )



-- There may be a better approach than these mapping functions, I'm not sure yet.


mapToOuterMsg : ( a, Cmd SharedMsg ) -> ( a, Cmd OuterMsg )
mapToOuterMsg ( model, cmdSharedMsg ) =
    ( model, Cmd.map SharedMsg cmdSharedMsg )


mapToOuterModel : OuterModel -> ( SharedModel, Cmd a ) -> ( OuterModel, Cmd a )
mapToOuterModel outerModel ( newSharedModel, cmd ) =
    ( { outerModel | sharedModel = newSharedModel }, cmd )


logCustomResourceConfigProblems : Project -> List OSTypes.Flavor -> ( SharedModel, Cmd SharedMsg ) -> ( SharedModel, Cmd SharedMsg )
logCustomResourceConfigProblems project flavors ( model, cmd ) =
    let
        { localization } =
            model.viewContext

        errorContext =
            ErrorContext
                (String.join " "
                    [ "link"
                    , pluralize localization.virtualComputerHardwareConfig
                    , "to the " ++ localization.openstackWithOwnKeystone ++ "'s custom resources"
                    ]
                )
                ErrorDebug
                (Just <|
                    String.join " "
                        [ "Check that every custom resource alias in the"
                        , localization.openstackWithOwnKeystone
                        , "configuration matches an alias used by the pci_passthrough:alias extra spec of"
                        , indefiniteArticle localization.virtualComputerHardwareConfig
                        , localization.virtualComputerHardwareConfig ++ "."
                        ]
                )
    in
    Helpers.UnifiedLimits.customResourceConfigProblems
        localization
        (GetterSetters.getCustomResources project model.viewContext)
        flavors
        |> List.foldl
            (\problem ( accModel, accCmds ) ->
                State.Error.processProjectStringError accModel project errorContext problem
                    |> Tuple.mapSecond (\problemCmd -> problemCmd :: accCmds)
            )
            ( model, [ cmd ] )
        |> Tuple.mapSecond Cmd.batch


pipelineCmdOuterModelMsg : (OuterModel -> ( OuterModel, Cmd OuterMsg )) -> ( OuterModel, Cmd OuterMsg ) -> ( OuterModel, Cmd OuterMsg )
pipelineCmdOuterModelMsg fn ( outerModel, outerCmd ) =
    let
        ( newModel, newCmd ) =
            fn outerModel
    in
    ( newModel, Cmd.batch [ outerCmd, newCmd ] )


updateUnderlying : OuterMsg -> OuterModel -> ( OuterModel, Cmd OuterMsg )
updateUnderlying outerMsg outerModel =
    let
        sharedModel =
            outerModel.sharedModel
    in
    case ( outerMsg, outerModel.viewState ) of
        ( SharedMsg sharedMsg, _ ) ->
            processSharedMsg sharedMsg outerModel

        -- TODO exact same structure for each page-specific case here. Is there a way to deduplicate or factor out?
        ( GetSupportMsg pageMsg, NonProjectView (GetSupport pageModel) ) ->
            let
                ( newPageModel, cmd, sharedMsg ) =
                    Page.GetSupport.update pageMsg sharedModel pageModel
            in
            ( { outerModel
                | viewState = NonProjectView <| GetSupport newPageModel
              }
            , Cmd.map GetSupportMsg cmd
            )
                |> pipelineCmdOuterModelMsg
                    (processSharedMsg sharedMsg)

        ( HelpAboutMsg pageMsg, NonProjectView HelpAbout ) ->
            let
                ( cmd, sharedMsg ) =
                    Page.HelpAbout.update pageMsg sharedModel
            in
            ( outerModel
            , Cmd.map HelpAboutMsg cmd
            )
                |> pipelineCmdOuterModelMsg
                    (processSharedMsg sharedMsg)

        ( HomeMsg pageMsg, NonProjectView (Home pageModel) ) ->
            let
                ( newPageModel, cmd, sharedMsg ) =
                    Page.Home.update pageMsg pageModel
            in
            ( { outerModel
                | viewState = NonProjectView <| Home newPageModel
              }
            , Cmd.map HomeMsg cmd
            )
                |> pipelineCmdOuterModelMsg
                    (processSharedMsg sharedMsg)

        ( LoginOpenstackMsg pageMsg, NonProjectView (Login (LoginOpenstack pageModel)) ) ->
            let
                ( newPageModel, cmd, sharedMsg ) =
                    Page.LoginOpenstack.update pageMsg sharedModel pageModel
            in
            ( { outerModel
                | viewState = NonProjectView <| Login <| LoginOpenstack newPageModel
              }
            , Cmd.map LoginOpenstackMsg cmd
            )
                |> pipelineCmdOuterModelMsg
                    (processSharedMsg sharedMsg)

        ( LoginPickerMsg pageMsg, NonProjectView LoginPicker ) ->
            let
                ( _, cmd, sharedMsg ) =
                    Page.LoginPicker.update pageMsg
            in
            ( { outerModel
                | viewState = NonProjectView <| LoginPicker
              }
            , Cmd.map LoginPickerMsg cmd
            )
                |> pipelineCmdOuterModelMsg
                    (processSharedMsg sharedMsg)

        ( MessageLogMsg pageMsg, NonProjectView (MessageLog pageModel) ) ->
            let
                ( newPageModel, cmd, sharedMsg ) =
                    Page.MessageLog.update pageMsg sharedModel pageModel
            in
            ( { outerModel
                | viewState = NonProjectView <| MessageLog newPageModel
              }
            , Cmd.map MessageLogMsg cmd
            )
                |> pipelineCmdOuterModelMsg
                    (processSharedMsg sharedMsg)

        ( SelectProjectRegionsMsg pageMsg, NonProjectView (SelectProjectRegions pageModel) ) ->
            let
                ( newPageModel, cmd, sharedMsg ) =
                    Page.SelectProjectRegions.update pageMsg sharedModel pageModel
            in
            ( { outerModel
                | viewState = NonProjectView <| SelectProjectRegions newPageModel
              }
            , Cmd.map SelectProjectRegionsMsg cmd
            )
                |> pipelineCmdOuterModelMsg
                    (processSharedMsg sharedMsg)

        ( SelectProjectsMsg pageMsg, NonProjectView (SelectProjects pageModel) ) ->
            let
                ( newPageModel, cmd, sharedMsg ) =
                    Page.SelectProjects.update pageMsg sharedModel pageModel
            in
            ( { outerModel
                | viewState = NonProjectView <| SelectProjects newPageModel
              }
            , Cmd.map SelectProjectsMsg cmd
            )
                |> pipelineCmdOuterModelMsg
                    (processSharedMsg sharedMsg)

        ( SettingsMsg pageMsg, NonProjectView (Settings pageModel) ) ->
            let
                ( newPageModel, cmd, sharedMsg ) =
                    Page.Settings.update pageMsg sharedModel pageModel
            in
            ( { outerModel
                | viewState = NonProjectView <| Settings newPageModel
              }
            , Cmd.map SettingsMsg cmd
            )
                |> pipelineCmdOuterModelMsg
                    (processSharedMsg sharedMsg)

        ( pageSpecificMsg, ProjectView projectId projectViewConstructor ) ->
            case GetterSetters.projectLookup sharedModel projectId of
                Just project ->
                    case ( pageSpecificMsg, projectViewConstructor ) of
                        -- This is the repetitive dispatch code that people warn you about when you use the nested Elm architecture.
                        -- Maybe there is a way to make it less repetitive (or at least more compact) in the future.
                        ( ProjectOverviewMsg pageMsg, ProjectOverview pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.ProjectOverview.update pageMsg project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        ProjectOverview newSharedModel
                              }
                            , Cmd.map ProjectOverviewMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( CredentialsMsg pageMsg, Credentials pageModel ) ->
                            let
                                ( newPageModel, cmd, sharedMsg ) =
                                    Page.Credentials.update pageMsg project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        Credentials newPageModel
                              }
                            , Cmd.map CredentialsMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( FloatingIpAssignMsg pageMsg, FloatingIpAssign pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.FloatingIpAssign.update pageMsg sharedModel project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        FloatingIpAssign newSharedModel
                              }
                            , Cmd.map FloatingIpAssignMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( FloatingIpListMsg pageMsg, FloatingIpList pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.FloatingIpList.update pageMsg project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        FloatingIpList newSharedModel
                              }
                            , Cmd.map FloatingIpListMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( ImageListMsg pageMsg, ImageList pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.ImageList.update pageMsg project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        ImageList newSharedModel
                              }
                            , Cmd.map ImageListMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( InstanceSourcePickerMsg pageMsg, InstanceSourcePicker pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.InstanceSourcePicker.update pageMsg project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        InstanceSourcePicker newSharedModel
                              }
                            , Cmd.map InstanceSourcePickerMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( FloatingIpCreateMsg pageMsg, FloatingIpCreate pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.FloatingIpCreate.update pageMsg sharedModel project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        FloatingIpCreate newSharedModel
                              }
                            , Cmd.map FloatingIpCreateMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( KeypairCreateMsg pageMsg, KeypairCreate pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.KeypairCreate.update pageMsg project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        KeypairCreate newSharedModel
                              }
                            , Cmd.map KeypairCreateMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( KeypairListMsg pageMsg, KeypairList pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.KeypairList.update pageMsg project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        KeypairList newSharedModel
                              }
                            , Cmd.map KeypairListMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( SecurityGroupDetailMsg pageMsg, SecurityGroupDetail pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.SecurityGroupDetail.update pageMsg sharedModel project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        SecurityGroupDetail newSharedModel
                              }
                            , Cmd.map SecurityGroupDetailMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( SecurityGroupListMsg pageMsg, SecurityGroupList pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.SecurityGroupList.update pageMsg project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        SecurityGroupList newSharedModel
                              }
                            , Cmd.map SecurityGroupListMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( ServerCreateMsg pageMsg, ServerCreate pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.ServerCreate.update pageMsg sharedModel project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        ServerCreate newSharedModel
                              }
                            , Cmd.map ServerCreateMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( ServerCreateImageMsg pageMsg, ServerCreateImage pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.ServerCreateImage.update pageMsg sharedModel project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        ServerCreateImage newSharedModel
                              }
                            , Cmd.map ServerCreateImageMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( ServerConsoleLogMsg pageMsg, ServerConsoleLog pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.ServerConsoleLog.update pageMsg project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        ServerConsoleLog newSharedModel
                              }
                            , Cmd.map ServerConsoleLogMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( ServerDetailMsg pageMsg, ServerDetail pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.ServerDetail.update pageMsg project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        ServerDetail newSharedModel
                              }
                            , Cmd.map ServerDetailMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( ServerListMsg pageMsg, ServerList pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.ServerList.update pageMsg sharedModel project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        ServerList newSharedModel
                              }
                            , Cmd.map ServerListMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( ServerResizeMsg pageMsg, ServerResize pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.ServerResize.update pageMsg sharedModel project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        ServerResize newSharedModel
                              }
                            , Cmd.map ServerResizeMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( ServerSecurityGroupsMsg pageMsg, ServerSecurityGroups pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.ServerSecurityGroups.update pageMsg sharedModel project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        ServerSecurityGroups newSharedModel
                              }
                            , Cmd.map ServerSecurityGroupsMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( ShareCreateMsg pageMsg, ShareCreate pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.ShareCreate.update pageMsg project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        ShareCreate newSharedModel
                              }
                            , Cmd.map ShareCreateMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( ShareDetailMsg pageMsg, ShareDetail pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.ShareDetail.update pageMsg pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        ShareDetail newSharedModel
                              }
                            , Cmd.map ShareDetailMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( ShareListMsg pageMsg, ShareList pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.ShareList.update pageMsg project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        ShareList newSharedModel
                              }
                            , Cmd.map ShareListMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( ObjectStorageListMsg pageMsg, ObjectStorageList pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.ObjectStorageList.update pageMsg project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        ObjectStorageList newSharedModel
                              }
                            , Cmd.map ObjectStorageListMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( ObjectStorageContainerCreateMsg pageMsg, ObjectStorageContainerCreate pageModel ) ->
                            let
                                ( newPageModel, cmd, sharedMsg ) =
                                    Page.ObjectStorageContainerCreate.update pageMsg project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        ObjectStorageContainerCreate newPageModel
                              }
                            , Cmd.map ObjectStorageContainerCreateMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( ObjectStorageContainerDetailMsg pageMsg, ObjectStorageContainerDetail pageModel ) ->
                            let
                                ( newPageModel, cmd, sharedMsg ) =
                                    Page.ObjectStorageContainerDetail.update pageMsg project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        ObjectStorageContainerDetail newPageModel
                              }
                            , Cmd.map ObjectStorageContainerDetailMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( VolumeAttachMsg pageMsg, VolumeAttach pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.VolumeAttach.update pageMsg sharedModel project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        VolumeAttach newSharedModel
                              }
                            , Cmd.map VolumeAttachMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( VolumeCreateMsg pageMsg, VolumeCreate pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.VolumeCreate.update pageMsg project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        VolumeCreate newSharedModel
                              }
                            , Cmd.map VolumeCreateMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( VolumeDetailMsg pageMsg, VolumeDetail pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.VolumeDetail.update pageMsg project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        VolumeDetail newSharedModel
                              }
                            , Cmd.map VolumeDetailMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( VolumeListMsg pageMsg, VolumeList pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.VolumeList.update pageMsg project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        VolumeList newSharedModel
                              }
                            , Cmd.map VolumeListMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        ( VolumeMountInstructionsMsg pageMsg, VolumeMountInstructions pageModel ) ->
                            let
                                ( newSharedModel, cmd, sharedMsg ) =
                                    Page.VolumeMountInstructions.update pageMsg project pageModel
                            in
                            ( { outerModel
                                | viewState =
                                    ProjectView projectId <|
                                        VolumeMountInstructions newSharedModel
                              }
                            , Cmd.map VolumeMountInstructionsMsg cmd
                            )
                                |> pipelineCmdOuterModelMsg
                                    (processSharedMsg sharedMsg)

                        _ ->
                            -- This is not great because it allows us to forget to write a case statement above, but I don't know of a nicer way to write a catchall case for when a page-specific Msg is received for an inapplicable page.
                            ( outerModel, Cmd.none )

                Nothing ->
                    ( outerModel, Cmd.none )

        ( _, _ ) ->
            -- This is not great because it allows us to forget to write a case statement above, but I don't know of a nicer way to write a catchall case for when a page-specific Msg is received for an inapplicable page.
            ( outerModel, Cmd.none )


processSharedMsg : SharedMsg -> OuterModel -> ( OuterModel, Cmd OuterMsg )
processSharedMsg sharedMsg outerModel =
    let
        { sharedModel } =
            outerModel

        { viewContext } =
            sharedModel
    in
    case sharedMsg of
        ChangeSystemThemePreference preference ->
            let
                { style } =
                    sharedModel

                { styleMode } =
                    style

                newStyleMode =
                    { styleMode | systemPreference = Just preference }

                newStyle =
                    { style | styleMode = newStyleMode }

                newPalette =
                    toExoPalette newStyle

                newViewContext =
                    { viewContext | palette = newPalette }
            in
            mapToOuterModel outerModel
                ( { sharedModel
                    | style = newStyle
                    , viewContext = newViewContext
                  }
                , Cmd.none
                )

        Logout ->
            ( outerModel, Ports.logout () )

        Batch sharedMsgs ->
            List.foldl
                (\msg ( model, cmd ) ->
                    let
                        ( newModel, newCmd ) =
                            processSharedMsg msg model
                    in
                    ( newModel, Cmd.batch [ cmd, newCmd ] )
                )
                ( outerModel, Cmd.none )
                sharedMsgs

        ToastMsg subMsg ->
            Toast.update ToastMsg subMsg outerModel.sharedModel
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        RequestBanners ->
            ( sharedModel, requestBanners ReceiveBanners outerModel.sharedModel.banners )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        DismissBanner bannerId ->
            let
                oldBanners =
                    sharedModel.banners

                newBanners =
                    { oldBanners | dismissedBanners = Set.insert bannerId sharedModel.banners.dismissedBanners }

                newSharedModel =
                    { sharedModel | banners = newBanners }
            in
            ( { outerModel | sharedModel = newSharedModel }, Cmd.none )

        ReceiveBanners errorContext res ->
            (case res of
                Ok banners ->
                    let
                        ( newBanners, cmd ) =
                            receiveBanners
                                sharedModel.banners
                                (banners
                                    -- Append app version update banner if required.
                                    ++ (if
                                            Helpers.isAppUpdateAvailable sharedModel
                                                && sharedModel.viewContext.appVersionUpdateNotificationsEnabled
                                        then
                                            [ Helpers.appVersionUpdateBanner sharedModel ]

                                        else
                                            []
                                       )
                                )

                        newDismissedBanners =
                            let
                                newBannerIds =
                                    newBanners.banners
                                        |> List.map bannerId
                                        |> Set.fromList
                            in
                            -- Discard dismissed banners that are no longer relevant. Status page banners are pruned when their status page is read.
                            { newBanners
                                | dismissedBanners =
                                    Set.filter
                                        (\id -> Set.member id newBannerIds || Helpers.StatusPage.isStatusBannerId id)
                                        newBanners.dismissedBanners
                            }
                    in
                    ( { sharedModel | banners = newDismissedBanners }, cmd )

                Err err ->
                    State.Error.processSynchronousApiError sharedModel errorContext err
            )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        RequestAppVersion ->
            ApiModelHelpers.requestAppVersion sharedModel
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveAppVersion errorContext res ->
            (case res of
                Ok version ->
                    ( { sharedModel
                        | latestVersion =
                            RDPP.RemoteDataPlusPlus
                                (RDPP.DoHave version sharedModel.clientCurrentTime)
                                (RDPP.NotLoading Nothing)
                      }
                    , Cmd.none
                    )

                Err err ->
                    State.Error.processSynchronousApiError sharedModel errorContext err
            )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveStatusPage keystoneHostname result ->
            let
                updateStatusPage maybeStatusPage =
                    case result of
                        Ok newData ->
                            Just <|
                                RDPP.RemoteDataPlusPlus
                                    (RDPP.DoHave newData sharedModel.clientCurrentTime)
                                    (RDPP.NotLoading Nothing)

                        Err error ->
                            -- Stay silent and keep the last data we had; the next poll tries again.
                            maybeStatusPage
                                |> Maybe.withDefault RDPP.empty
                                |> RDPP.setNotLoading (Just ( error, sharedModel.clientCurrentTime ))
                                |> Just

                withStatusPage =
                    { sharedModel | statusPages = Dict.update keystoneHostname updateStatusPage sharedModel.statusPages }

                newSharedModel =
                    case result of
                        Ok _ ->
                            let
                                oldBanners =
                                    withStatusPage.banners
                            in
                            { withStatusPage
                                | banners =
                                    { oldBanners
                                        | dismissedBanners =
                                            Helpers.StatusPage.pruneDismissedStatusBanners keystoneHostname
                                                (Helpers.StatusPage.banners withStatusPage)
                                                oldBanners.dismissedBanners
                                    }
                            }

                        Err _ ->
                            withStatusPage
            in
            ( { outerModel | sharedModel = newSharedModel }, Cmd.none )

        NetworkConnection online ->
            let
                nextSharedModel =
                    { sharedModel | networkConnectivity = Just online }
            in
            State.Error.processConnectivityError nextSharedModel online
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveWebLock ( resource, granted ) ->
            if granted then
                -- We have the lock.
                let
                    webLock =
                        Helpers.WebLock.resourceIdToWebLock resource
                in
                case webLock of
                    Just (Helpers.WebLock.ProjectMsg projectIdentifier innerMsg) ->
                        case GetterSetters.projectLookup sharedModel projectIdentifier of
                            Just project ->
                                -- Handle this like a normal project-specific message.
                                processProjectSpecificMsg outerModel project innerMsg

                            Nothing ->
                                -- We couldn't find the project.
                                ( outerModel, Cmd.none )

                    _ ->
                        -- Unrecognized web lock resource id.
                        ( outerModel, Cmd.none )

            else
                -- We were denied the lock, do nothing.
                ( outerModel, Cmd.none )

        MsgChangeWindowSize x y ->
            ( { sharedModel
                | viewContext =
                    { viewContext
                        | windowSize = { width = x, height = y }
                    }
              }
            , Cmd.none
            )
                |> mapToOuterModel outerModel

        VisibilityChanged visibility ->
            (case visibility of
                Browser.Events.Visible ->
                    -- The page or tab has just become visible.
                    -- Fetch the latest app version.
                    ApiModelHelpers.requestAppVersion sharedModel

                Browser.Events.Hidden ->
                    ( sharedModel, Cmd.none )
            )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        Tick interval time ->
            processTick outerModel interval time
                |> mapToOuterModel outerModel

        DoOrchestration posixTime ->
            Orchestration.orchModel outerModel.viewState sharedModel posixTime
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        HandleApiErrorWithBody maybeProjectIdentifier errorContext error ->
            case maybeProjectIdentifier |> Maybe.andThen (GetterSetters.projectLookup sharedModel) of
                Just project ->
                    State.Error.processProjectSynchronousApiError sharedModel project errorContext error
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Nothing ->
                    State.Error.processSynchronousApiError sharedModel errorContext error
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        RequestUnscopedToken openstackLoginUnscoped ->
            let
                creds =
                    -- A host typed without a protocol gets https and, if it gives no port, port 5000. A URL with no path gets "/v3"
                    { openstackLoginUnscoped
                        | authUrl =
                            State.Auth.authUrlWithPortAndVersion openstackLoginUnscoped.authUrl
                    }
            in
            ( outerModel, Rest.Keystone.requestUnscopedAuthToken sharedModel.cloudCorsProxyUrl Nothing creds )
                |> mapToOuterMsg

        RetryUnscopedToken creds firstError ->
            ( outerModel, Rest.Keystone.requestUnscopedAuthToken sharedModel.cloudCorsProxyUrl (Just firstError) creds )
                |> mapToOuterMsg

        StartCredentialFileLoginChain intents ->
            let
                resetSharedModel =
                    State.LoginChain.abandonCredentialFileChain sharedModel
            in
            case intents of
                [] ->
                    ( { outerModel | sharedModel = resetSharedModel }, Cmd.none )

                firstIntent :: remainingIntents ->
                    let
                        correctedIntent =
                            { firstIntent | authUrl = State.Auth.authUrlWithPortAndVersion firstIntent.authUrl }
                    in
                    ( { outerModel
                        | sharedModel =
                            { resetSharedModel
                                | pendingLoginIntents = remainingIntents
                                , activeLoginIntent = Just correctedIntent
                            }
                      }
                    , Rest.Keystone.requestCredentialFileLoginToken sharedModel.cloudCorsProxyUrl resetSharedModel.loginChainGeneration Nothing correctedIntent
                        |> Cmd.map SharedMsg
                    )

        ReceiveCredentialFileLoginToken generation intent result ->
            if
                not (State.LoginChain.acceptsResponse sharedModel.loginChainGeneration generation)
                    || sharedModel.activeLoginIntent
                    /= Just intent
            then
                ( outerModel, Cmd.none )

            else
                let
                    modelWithoutActiveIntent =
                        { outerModel | sharedModel = { sharedModel | activeLoginIntent = Nothing } }
                in
                case ( result, Rest.Keystone.retryOnPort5000 intent.authUrl result ) of
                    ( Err error, Just retryUrl ) ->
                        let
                            retryIntent =
                                { intent | authUrl = retryUrl }
                        in
                        ( { outerModel | sharedModel = { sharedModel | activeLoginIntent = Just retryIntent } }
                        , Rest.Keystone.requestCredentialFileLoginToken sharedModel.cloudCorsProxyUrl generation (Just error) retryIntent
                            |> Cmd.map SharedMsg
                        )

                    ( Err error, Nothing ) ->
                        let
                            errorContext =
                                ErrorContext
                                    ("log into OpenStack " ++ viewContext.localization.unitOfTenancy ++ " \"" ++ intent.name ++ "\"")
                                    ErrorCrit
                                    (Just
                                        ("Check with your "
                                            ++ viewContext.localization.openstackWithOwnKeystone
                                            ++ " administrator to ensure you have access to this "
                                            ++ viewContext.localization.unitOfTenancy
                                            ++ "."
                                        )
                                    )
                        in
                        State.Error.processSynchronousApiError modelWithoutActiveIntent.sharedModel errorContext error
                            |> mapToOuterMsg
                            |> mapToOuterModel modelWithoutActiveIntent
                            |> pipelineCmdOuterModelMsg startNextLoginIntent

                    ( Ok response, _ ) ->
                        processSharedMsg
                            (ReceiveProjectScopedToken
                                intent.authUrl
                                (Just intent.appCredential)
                                intent.regionName
                                HelperTypes.CredentialFileLogin
                                response
                            )
                            modelWithoutActiveIntent

        ReceiveProjectScopedToken keystoneUrl maybeAppCredential maybeRequestedRegionId origin ( metadata, response ) ->
            case Rest.Keystone.decodeScopedAuthToken <| Http.GoodStatus_ metadata response of
                Err error ->
                    State.Error.processStringError
                        sharedModel
                        (ErrorContext
                            "decode scoped auth token"
                            ErrorCrit
                            Nothing
                        )
                        error
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel
                        |> pipelineCmdOuterModelMsg (continueCredentialFileChainAfter origin)

                Ok authToken ->
                    let
                        -- Two clouds can hand out the same project UUID, so the cloud is part of
                        -- what makes this login the same project as one already held. Without it a
                        -- login to one cloud would stamp its token, endpoints and application
                        -- credential onto a same-numbered project on another.
                        isSameProjectAsLogin : Project -> Bool
                        isSameProjectAsLogin p =
                            p.auth.project.uuid
                                == authToken.project.uuid
                                && Helpers.Url.sameHost keystoneUrl p.endpoints.keystone

                        updateTokenForExistingProjects : OuterModel -> ( OuterModel, Cmd OuterMsg )
                        updateTokenForExistingProjects outerModel_ =
                            sharedModel.projects
                                |> List.filter isSameProjectAsLogin
                                |> List.map
                                    (\p ->
                                        let
                                            -- If this token came from an application credential login, store that
                                            -- credential so future token refreshes use it instead of a stale one
                                            projectWithFreshSecret =
                                                case maybeAppCredential of
                                                    Just appCredential ->
                                                        { p | secret = ApplicationCredential appCredential }

                                                    Nothing ->
                                                        p
                                        in
                                        \outerModel__ ->
                                            State.Auth.projectUpdateAuthToken outerModel__ projectWithFreshSecret authToken
                                                |> mapToOuterMsg
                                    )
                                |> List.foldl pipelineCmdOuterModelMsg ( outerModel_, Cmd.none )

                        handleCaseOfNewProject : OuterModel -> ( OuterModel, Cmd OuterMsg )
                        handleCaseOfNewProject outerModel_ =
                            let
                                maybeUnscopedProject =
                                    GetterSetters.unscopedProviderLookup outerModel_.sharedModel keystoneUrl
                                        |> Maybe.andThen (\provider -> GetterSetters.unscopedProjectLookup provider authToken.project.uuid)

                                matchingProjectRegionIds =
                                    outerModel_.sharedModel.projects
                                        |> List.filter isSameProjectAsLogin
                                        |> List.map (\p -> p.region |> Maybe.map .id)

                                catalogRegionIds =
                                    GetterSetters.getCatalogRegionIds authToken.catalog

                                -- A credential file can name the region its project lives in. When
                                -- it does, and the catalog agrees that region exists, use it rather
                                -- than asking a question we were handed the answer to.
                                maybeResolvedRegionId =
                                    case catalogRegionIds of
                                        [ singleRegionId ] ->
                                            Just singleRegionId

                                        _ ->
                                            maybeRequestedRegionId
                                                |> Maybe.andThen
                                                    (\requestedRegionId ->
                                                        if List.member requestedRegionId catalogRegionIds then
                                                            Just requestedRegionId

                                                        else
                                                            Nothing
                                                    )
                            in
                            if
                                GetterSetters.loginAlreadyImported maybeResolvedRegionId matchingProjectRegionIds
                                    && maybeUnscopedProject
                                    == Nothing
                                    && maybeAppCredential
                                    /= Nothing
                            then
                                -- An app-credential project we already hold in this region: don't
                                -- recreate project state. The same project in another region is a
                                -- different project and is imported below. Nothing moves on
                                -- screen either, so a login says so where the button was pressed
                                -- while a refresh passes through without a word.
                                noteProjectAlreadyAdded origin authToken.project.name outerModel_
                                    |> pipelineCmdOuterModelMsg (continueCredentialFileChainAfter origin)

                            else
                                case ( catalogRegionIds, maybeResolvedRegionId ) of
                                    ( [], _ ) ->
                                        State.Error.processStringError
                                            outerModel_.sharedModel
                                            (ErrorContext
                                                ("Get " ++ viewContext.localization.unitOfTenancy ++ " " ++ pluralize viewContext.localization.openstackSharingKeystoneWithAnother)
                                                ErrorCrit
                                                (Just ("Please check with your " ++ viewContext.localization.openstackWithOwnKeystone ++ " administrator or the Exosphere developers."))
                                            )
                                            ("Could not find any endpoints with " ++ Helpers.String.indefiniteArticle viewContext.localization.openstackSharingKeystoneWithAnother ++ " " ++ viewContext.localization.openstackSharingKeystoneWithAnother ++ " ID.")
                                            |> mapToOuterMsg
                                            |> mapToOuterModel outerModel_
                                            |> pipelineCmdOuterModelMsg (continueCredentialFileChainAfter origin)

                                    ( _, Just resolvedRegionId ) ->
                                        -- The region is settled, so create the project right now
                                        let
                                            navigateToCorrectPage : OuterModel -> ( OuterModel, Cmd OuterMsg )
                                            navigateToCorrectPage outerModel__ =
                                                -- If we're in an unscoped project selection flow, proceed there.
                                                -- Credential-file logins run one at a time, so completing this
                                                -- one starts the next intent before returning Home.
                                                case maybeUnscopedProject of
                                                    Just _ ->
                                                        case outerModel__.sharedModel.unscopedProviders of
                                                            [] ->
                                                                finishScopedTokenRequest origin outerModel__

                                                            firstUnscopedProvider :: _ ->
                                                                ( outerModel__
                                                                , Route.pushUrl
                                                                    outerModel__.sharedModel.viewContext
                                                                    (Route.SelectProjects firstUnscopedProvider.authUrl)
                                                                )

                                                    Nothing ->
                                                        finishScopedTokenRequest origin outerModel__

                                            removeMaybeUnscopedProject : OuterModel -> ( OuterModel, Cmd OuterMsg )
                                            removeMaybeUnscopedProject outerModel__ =
                                                case maybeUnscopedProject of
                                                    Just unscopedProject ->
                                                        removeUnscopedProject
                                                            keystoneUrl
                                                            unscopedProject.project.uuid
                                                            outerModel__

                                                    Nothing ->
                                                        ( outerModel__, Cmd.none )
                                        in
                                        createProject keystoneUrl maybeAppCredential authToken resolvedRegionId outerModel_
                                            |> pipelineCmdOuterModelMsg removeMaybeUnscopedProject
                                            |> pipelineCmdOuterModelMsg navigateToCorrectPage

                                    ( _, Nothing ) ->
                                        -- Multiple regions and nothing to settle them, ask the user
                                        let
                                            oldSharedmodel =
                                                outerModel_.sharedModel

                                            newModel =
                                                { oldSharedmodel
                                                    | heldLoginTokens =
                                                        State.LoginChain.holdToken
                                                            { keystoneUrl = keystoneUrl
                                                            , authToken = authToken
                                                            , appCredential = maybeAppCredential
                                                            }
                                                            oldSharedmodel.heldLoginTokens
                                                }
                                        in
                                        ( newModel
                                        , Route.pushUrl
                                            outerModel_.sharedModel.viewContext
                                            (Route.SelectProjectRegions keystoneUrl authToken.project.uuid)
                                        )
                                            |> mapToOuterMsg
                                            |> mapToOuterModel outerModel_
                    in
                    ( outerModel, Cmd.none )
                        |> pipelineCmdOuterModelMsg updateTokenForExistingProjects
                        |> pipelineCmdOuterModelMsg handleCaseOfNewProject

        CreateProjectsFromRegionSelections keystoneUrl projectUuid regionIds ->
            let
                dealWithNextProject : OuterModel -> ( OuterModel, Cmd OuterMsg )
                dealWithNextProject outerModel_ =
                    let
                        maybeNextUnscopedProject =
                            GetterSetters.unscopedProviderLookup outerModel_.sharedModel keystoneUrl
                                |> Maybe.map .projectsAvailable
                                |> Maybe.map (RDPP.withDefault [])
                                |> Maybe.andThen List.head
                    in
                    case maybeNextUnscopedProject of
                        Just nextUnscopedProject ->
                            -- user to choose regions for next unscoped project
                            ( outerModel_
                            , Route.pushUrl
                                outerModel_.sharedModel.viewContext
                                (Route.SelectProjectRegions keystoneUrl nextUnscopedProject.project.uuid)
                            )

                        Nothing ->
                            -- no more unscoped projects to choose regions for
                            startNextLoginIntent outerModel_
            in
            case State.LoginChain.findHeldToken keystoneUrl projectUuid sharedModel.heldLoginTokens of
                Just tokenWithCred ->
                    regionIds
                        |> List.map (createProject keystoneUrl tokenWithCred.appCredential tokenWithCred.authToken)
                        |> List.foldl pipelineCmdOuterModelMsg ( outerModel, Cmd.none )
                        |> pipelineCmdOuterModelMsg (removeUnscopedProject keystoneUrl projectUuid)
                        -- Retire this token before starting the next login.
                        |> pipelineCmdOuterModelMsg (releaseHeldToken keystoneUrl projectUuid)
                        |> pipelineCmdOuterModelMsg dealWithNextProject

                Nothing ->
                    -- Could not find auth token, nothing to do
                    ( outerModel, Cmd.none )

        ReceiveUnscopedAuthToken keystoneUrl ( metadata, response ) ->
            case Rest.Keystone.decodeUnscopedAuthToken <| Http.GoodStatus_ metadata response of
                Err error ->
                    State.Error.processStringError
                        sharedModel
                        (ErrorContext
                            "decode unscoped auth token"
                            ErrorCrit
                            Nothing
                        )
                        error
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Ok authToken ->
                    case
                        GetterSetters.unscopedProviderLookup sharedModel keystoneUrl
                    of
                        Just unscopedProvider ->
                            -- We already have an unscoped provider in the model with the same auth URL, update its token
                            State.Auth.unscopedProviderUpdateAuthToken
                                sharedModel
                                unscopedProvider
                                authToken
                                |> mapToOuterMsg
                                |> mapToOuterModel outerModel

                        Nothing ->
                            -- We don't have an unscoped provider with the same auth URL, create it
                            createUnscopedProvider sharedModel authToken keystoneUrl
                                |> mapToOuterMsg
                                |> mapToOuterModel outerModel

        ReceiveUnscopedProjects keystoneUrl errorContext result ->
            case GetterSetters.unscopedProviderLookup sharedModel keystoneUrl of
                Just provider ->
                    case result of
                        Ok unscopedProjects ->
                            let
                                newProvider =
                                    { provider
                                        | projectsAvailable =
                                            RDPP.RemoteDataPlusPlus
                                                (RDPP.DoHave unscopedProjects sharedModel.clientCurrentTime)
                                                (RDPP.NotLoading Nothing)
                                    }

                                newSharedModel =
                                    GetterSetters.modelUpdateUnscopedProvider sharedModel newProvider

                                newOuterModel =
                                    { outerModel | sharedModel = newSharedModel }
                            in
                            -- If we are not already on a SelectProjects view, then go there
                            case outerModel.viewState of
                                NonProjectView (SelectProjects _) ->
                                    ( newOuterModel, Cmd.none )

                                _ ->
                                    ( newOuterModel
                                    , Route.pushUrl viewContext (Route.SelectProjects keystoneUrl)
                                    )

                        Err e ->
                            let
                                newProvider =
                                    { provider | projectsAvailable = RDPP.setNotLoading (Just ( e, sharedModel.clientCurrentTime )) provider.projectsAvailable }

                                newSharedModel =
                                    GetterSetters.modelUpdateUnscopedProvider sharedModel newProvider
                            in
                            State.Error.processSynchronousApiError newSharedModel errorContext e
                                |> mapToOuterMsg
                                |> mapToOuterModel outerModel

                Nothing ->
                    -- Provider not found, may have been removed, nothing to do
                    ( outerModel, Cmd.none )

        ReceiveUnscopedRegions keystoneUrl errorContext result ->
            case GetterSetters.unscopedProviderLookup sharedModel keystoneUrl of
                Just provider ->
                    case result of
                        Ok unscopedRegions ->
                            let
                                newProvider =
                                    { provider
                                        | regionsAvailable =
                                            RDPP.RemoteDataPlusPlus
                                                (RDPP.DoHave unscopedRegions sharedModel.clientCurrentTime)
                                                (RDPP.NotLoading Nothing)
                                    }

                                newSharedModel =
                                    GetterSetters.modelUpdateUnscopedProvider sharedModel newProvider

                                newOuterModel =
                                    { outerModel | sharedModel = newSharedModel }
                            in
                            ( newOuterModel, Cmd.none )

                        Err e ->
                            let
                                newProvider =
                                    { provider | regionsAvailable = RDPP.setNotLoading (Just ( e, sharedModel.clientCurrentTime )) provider.regionsAvailable }

                                newSharedModel =
                                    GetterSetters.modelUpdateUnscopedProvider sharedModel newProvider
                            in
                            State.Error.processSynchronousApiError newSharedModel errorContext e
                                |> mapToOuterMsg
                                |> mapToOuterModel outerModel

                Nothing ->
                    -- Provider not found, may have been removed, nothing to do
                    ( outerModel, Cmd.none )

        RequestProjectScopedToken keystoneUrl selectedUnscopedProjects ->
            case GetterSetters.unscopedProviderLookup sharedModel keystoneUrl of
                Just provider ->
                    let
                        buildLoginRequest : UnscopedProviderProject -> Cmd SharedMsg
                        buildLoginRequest project =
                            Rest.Keystone.requestScopedAuthToken
                                sharedModel.cloudCorsProxyUrl
                                HelperTypes.UserLogin
                                Nothing
                            <|
                                OSTypes.TokenCreds
                                    keystoneUrl
                                    provider.token
                                    project.project.uuid

                        loginRequests =
                            List.map buildLoginRequest selectedUnscopedProjects
                                |> Cmd.batch

                        selectedProjectUuids =
                            List.map (\p -> p.project.uuid) selectedUnscopedProjects

                        notSelectedProjectUuids =
                            provider.projectsAvailable
                                |> RDPP.withDefault []
                                |> List.map (\p -> p.project.uuid)
                                |> List.filter (\uuid -> not (List.member uuid selectedProjectUuids))

                        removeNotSelectedUnscopedProjects : OuterModel -> ( OuterModel, Cmd OuterMsg )
                        removeNotSelectedUnscopedProjects outerModel_ =
                            notSelectedProjectUuids
                                |> List.map (removeUnscopedProject keystoneUrl)
                                |> List.foldl pipelineCmdOuterModelMsg ( outerModel_, Cmd.none )
                    in
                    ( outerModel
                    , Cmd.map SharedMsg loginRequests
                    )
                        |> pipelineCmdOuterModelMsg removeNotSelectedUnscopedProjects

                Nothing ->
                    State.Error.processStringError
                        sharedModel
                        (ErrorContext
                            ("look for OpenStack provider with Keystone URL " ++ keystoneUrl)
                            ErrorCrit
                            Nothing
                        )
                        "Provider could not found in Exosphere's list of Providers."
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ProjectMsg projectIdentifier innerMsg ->
            case GetterSetters.projectLookup sharedModel projectIdentifier of
                Nothing ->
                    -- Project not found, may have been removed, nothing to do
                    ( outerModel, Cmd.none )

                Just project ->
                    processProjectSpecificMsg outerModel project innerMsg

        OpenNewWindow url ->
            ( outerModel, Ports.openNewWindow url )

        LinkClicked urlRequest ->
            case urlRequest of
                Browser.Internal url ->
                    let
                        modelBeforeNavigation =
                            abandonCredentialFileLoginChainIfSelectingRegions outerModel
                    in
                    ( modelBeforeNavigation, Browser.Navigation.pushUrl viewContext.navigationKey (Url.toString url) )

                Browser.External url ->
                    ( outerModel, Browser.Navigation.load url )

        UrlChanged url ->
            ViewStateHelpers.navigateToPage url outerModel

        SelectTheme themeChoice ->
            let
                oldStyle =
                    sharedModel.style

                oldStyleMode =
                    oldStyle.styleMode

                newStyleMode =
                    { oldStyleMode | theme = themeChoice }

                newStyle =
                    { oldStyle | styleMode = newStyleMode }
            in
            ( { sharedModel
                | style = newStyle
                , viewContext = { viewContext | palette = toExoPalette newStyle }
              }
            , Cmd.none
            )
                |> mapToOuterModel outerModel

        NoOp ->
            ( outerModel, Cmd.none )

        SetExperimentalFeaturesEnabled choice ->
            ( { sharedModel | viewContext = { viewContext | experimentalFeaturesEnabled = choice } }, Cmd.none )
                |> mapToOuterModel outerModel

        SetAppVersionUpdateNotificationsEnabled choice ->
            ( { sharedModel | viewContext = { viewContext | appVersionUpdateNotificationsEnabled = choice } }, Cmd.none )
                |> mapToOuterModel outerModel

        TogglePopover popoverId ->
            ( { sharedModel
                | viewContext =
                    { viewContext
                        | showPopovers =
                            if Set.member popoverId sharedModel.viewContext.showPopovers then
                                Set.remove popoverId sharedModel.viewContext.showPopovers

                            else
                                Set.insert popoverId sharedModel.viewContext.showPopovers
                    }
              }
            , Cmd.none
            )
                |> mapToOuterModel outerModel


processTick : OuterModel -> TickInterval -> Time.Posix -> ( SharedModel, Cmd OuterMsg )
processTick outerModel interval time =
    let
        orchestrationCmd =
            if interval == 5 then
                Task.perform DoOrchestration Time.now

            else
                Cmd.none

        sharedModel =
            outerModel.sharedModel
    in
    ( { sharedModel | clientCurrentTime = time }
    , orchestrationCmd |> Cmd.map SharedMsg
    )


processProjectSpecificMsg : OuterModel -> Project -> ProjectSpecificMsgConstructor -> ( OuterModel, Cmd OuterMsg )
processProjectSpecificMsg outerModel project msg =
    let
        sharedModel =
            outerModel.sharedModel

        { viewContext } =
            sharedModel

        processProjectStringError : SharedModel -> ErrorContext -> String -> ( SharedModel, Cmd SharedMsg )
        processProjectStringError model errorContext error =
            State.Error.processProjectStringError model project errorContext error

        processProjectSynchronousApiError : SharedModel -> ErrorContext -> HttpErrorWithBody -> ( SharedModel, Cmd SharedMsg )
        processProjectSynchronousApiError model errorContext error =
            State.Error.processProjectSynchronousApiError model project errorContext error
    in
    case msg of
        PrepareCredentialedRequest requestProto posixTime ->
            let
                -- Add proxy URL
                requestNeedingToken =
                    requestProto sharedModel.cloudCorsProxyUrl

                currentTimeMillis =
                    posixTime |> Time.posixToMillis

                tokenExpireTimeMillis =
                    project.auth.expiresAt |> Time.posixToMillis

                tokenExpired =
                    -- Token expiring within 5 minutes
                    tokenExpireTimeMillis < currentTimeMillis + 300000
            in
            if not tokenExpired then
                -- Token still valid, fire the request with current token
                ( sharedModel, requestNeedingToken project.auth.tokenValue )
                    |> mapToOuterMsg
                    |> mapToOuterModel outerModel

            else
                -- Token is expired (or nearly expired) so we add request to list of pending requests and refresh that token
                let
                    newPQRs =
                        ( GetterSetters.projectIdentifier project, requestNeedingToken )
                            :: outerModel.pendingCredentialedRequests

                    cmdResult =
                        State.Auth.requestAuthToken sharedModel project

                    newOuterModel =
                        { outerModel | pendingCredentialedRequests = newPQRs }
                in
                case cmdResult of
                    Err e ->
                        let
                            errorContext =
                                ErrorContext
                                    ("Refresh authentication token for " ++ viewContext.localization.unitOfTenancy ++ " " ++ project.auth.project.name)
                                    ErrorCrit
                                    (Just ("Please remove this " ++ viewContext.localization.unitOfTenancy ++ " from Exosphere and add it again."))
                        in
                        processProjectStringError sharedModel errorContext e
                            |> mapToOuterMsg
                            |> mapToOuterModel newOuterModel

                    Ok cmd ->
                        ( sharedModel, cmd )
                            |> mapToOuterMsg
                            |> mapToOuterModel newOuterModel

        RemoveProject ->
            let
                newProjects =
                    List.filter (\p -> p.auth.project.uuid /= project.auth.project.uuid || p.region /= project.region) sharedModel.projects

                newOuterModel =
                    { outerModel | sharedModel = { sharedModel | projects = newProjects } }

                cmd =
                    -- if we are in a view specific to this project then navigate to the home page
                    case outerModel.viewState of
                        ProjectView projectId _ ->
                            if projectId == GetterSetters.projectIdentifier project then
                                Route.pushUrl sharedModel.viewContext Route.Home

                            else
                                Cmd.none

                        _ ->
                            Cmd.none
            in
            ( newOuterModel, cmd )

        EnsureDefaultSecurityGroup ->
            -- We expect to have a weblock when this is called.
            let
                maybeSecurityGroups =
                    project.securityGroups
                        -- Using `withDefault []` would be dangerous here because then we would recreate the default group.
                        -- We ought to proceed only when we know the list.
                        |> RDPP.toMaybe

                ( newProject, cmds ) =
                    case maybeSecurityGroups of
                        Just groups ->
                            Rest.Neutron.ensureDefaultSecurityGroup sharedModel.viewContext project groups

                        _ ->
                            ( project, [] )

                newSharedModel =
                    GetterSetters.modelUpdateProject sharedModel newProject
            in
            ( newSharedModel, Cmd.batch cmds )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ServerMsg serverUuid serverMsgConstructor ->
            case GetterSetters.serverLookup project serverUuid of
                Nothing ->
                    let
                        errorContext =
                            ErrorContext
                                "receive results of API call for a specific server"
                                ErrorDebug
                                Nothing
                    in
                    processProjectStringError
                        sharedModel
                        errorContext
                        (String.join " "
                            [ toTitleCase viewContext.localization.virtualComputer
                            , serverUuid
                            , "does not exist in the model, it may have been deleted."
                            ]
                        )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Just server ->
                    processServerSpecificMsg outerModel project server serverMsgConstructor

        RequestImageVisibilityChange imageUuid visibility ->
            ( outerModel, Rest.Glance.requestChangeVisibility project imageUuid visibility ) |> mapToOuterMsg

        ReceiveDnsRecordSets sets ->
            Rest.Designate.receiveRecordSets sharedModel project sets
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveCreateDnsRecordSet _ (Ok data) ->
            Rest.Designate.receiveCreateRecordSet sharedModel project data
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveDeleteDnsRecordSet _ (Ok data) ->
            Rest.Designate.receiveDeleteRecordSet sharedModel project data
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveCreateDnsRecordSet context (Err e) ->
            processProjectSynchronousApiError sharedModel context e
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveDeleteDnsRecordSet context (Err e) ->
            processProjectSynchronousApiError sharedModel context e
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        RequestCreateServer pageModel networkUuid flavorId ->
            let
                customWorkFlowSource =
                    if pageModel.includeWorkflow && Maybe.withDefault False pageModel.workflowInputIsValid then
                        Just
                            { repository = pageModel.workflowInputRepository
                            , reference = pageModel.workflowInputReference
                            , path = pageModel.workflowInputPath
                            }

                    else
                        Nothing

                createServerRequest =
                    { name = pageModel.serverName
                    , count = pageModel.count
                    , imageUuid = pageModel.imageUuid
                    , flavorId = flavorId
                    , volBackedSizeGb =
                        pageModel.volSizeTextInput
                            |> Maybe.andThen Style.Widgets.NumericTextInput.NumericTextInput.toMaybe
                    , networkUuid = networkUuid
                    , keypairName = pageModel.keypairName
                    , securityGroupUuid = pageModel.securityGroupUuid
                    , userData =
                        Helpers.renderUserDataTemplate
                            project
                            pageModel.userDataTemplate
                            pageModel.keypairName
                            (pageModel.deployGuacamole |> Maybe.withDefault False)
                            pageModel.deployDesktopEnvironment
                            customWorkFlowSource
                            pageModel.installOperatingSystemUpdates
                            sharedModel.instanceConfigMgtRepoUrl
                            sharedModel.instanceConfigMgtRepoCheckout
                            pageModel.injectOpenStackCredentials
                    , metadata =
                        Helpers.newServerMetadata
                            currentExoServerVersion
                            sharedModel.clientUuid
                            (pageModel.deployGuacamole |> Maybe.withDefault False)
                            pageModel.deployDesktopEnvironment
                            project.auth.user.name
                            pageModel.floatingIpCreationOption
                            customWorkFlowSource
                    }
            in
            ( outerModel, Rest.Nova.requestCreateServer viewContext project createServerRequest )
                |> mapToOuterMsg

        RequestCreateShare name description size protocol shareTypeName ->
            let
                createShareRequest =
                    { name = name
                    , description = description
                    , size = size
                    , protocol = protocol
                    , shareType = shareTypeName
                    , metadata =
                        Dict.fromList
                            [ -- Identify the client that created the share.
                              ( "exoClientUuid"
                              , UUID.toString sharedModel.clientUuid
                              )
                            ]
                    }
            in
            case project.endpoints.manila of
                Just manilaUrl ->
                    ( outerModel, OSShares.requestCreateShare project manilaUrl createShareRequest )
                        |> mapToOuterMsg

                Nothing ->
                    processProjectStringError
                        sharedModel
                        (ErrorContext
                            ("create " ++ Helpers.String.indefiniteArticle viewContext.localization.share ++ " " ++ viewContext.localization.share ++ " with name " ++ createShareRequest.name)
                            ErrorCrit
                            (Just <|
                                "Confirm that your "
                                    ++ viewContext.localization.unitOfTenancy
                                    ++ " supports "
                                    ++ pluralize viewContext.localization.share
                                    ++ ", perhaps check with your "
                                    ++ viewContext.localization.openstackWithOwnKeystone
                                    ++ " administrator."
                            )
                        )
                        ("Could not determine " ++ viewContext.localization.share ++ " endpoint.")
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        RequestCreateVolume name size ->
            let
                createVolumeRequest =
                    { name = name
                    , size = size
                    }
            in
            ( outerModel, OSVolumes.requestCreateVolume project createVolumeRequest )
                |> mapToOuterMsg

        RequestDeleteVolume volumeUuid ->
            ( outerModel, OSVolumes.requestDeleteVolume project volumeUuid )
                |> mapToOuterMsg

        RequestDeleteVolumeSnapshot snapshotUuid ->
            ( outerModel, OSVolumes.requestDeleteVolumeSnapshot project snapshotUuid )
                |> mapToOuterMsg

        RequestDetachVolume volumeUuid ->
            let
                maybeVolume =
                    GetterSetters.volumeLookup project volumeUuid

                maybeServer =
                    maybeVolume
                        |> Maybe.map .uuid
                        |> Maybe.map (GetterSetters.getServerUuidsByVolumeAttached project)
                        |> Maybe.andThen List.head
                        |> Maybe.andThen (GetterSetters.serverLookup project)
            in
            case maybeServer of
                Just server ->
                    let
                        serverHasVolumeMetadata =
                            List.any (\{ key } -> key == OSTypes.volumeExoTags.serverMetadata ++ volumeUuid) server.osProps.details.metadata

                        newProject =
                            GetterSetters.projectUpsertServerVolumeAction project
                                server.osProps.uuid
                                { action = ServerVolumeActions.DetachVolume volumeUuid
                                , status = ServerVolumeActions.Pending
                                }
                    in
                    ( GetterSetters.modelUpdateProject sharedModel newProject
                    , Cmd.batch
                        [ OSSvrVols.requestDetachVolume newProject server.osProps.uuid volumeUuid
                        , if
                            serverHasVolumeMetadata
                                && -- You can't update metadata when the server is `shelved_offloaded`.
                                   (server.osProps.details.openstackStatus
                                        /= OSTypes.ServerShelvedOffloaded
                                   )
                          then
                            Rest.Nova.requestDeleteServerMetadata newProject server.osProps.uuid (OSTypes.volumeExoTags.serverMetadata ++ volumeUuid)

                          else
                            Cmd.none
                        ]
                    )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Nothing ->
                    processProjectStringError
                        sharedModel
                        (ErrorContext
                            ("look for server UUID with attached " ++ viewContext.localization.blockDevice ++ " " ++ volumeUuid)
                            ErrorCrit
                            Nothing
                        )
                        ("Could not determine server attached to this " ++ viewContext.localization.blockDevice ++ ".")
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        RequestCreateProjectFloatingIp maybeIp ->
            case GetterSetters.getExternalNetwork project of
                Nothing ->
                    processProjectStringError
                        sharedModel
                        (ErrorContext
                            ("create " ++ Helpers.String.indefiniteArticle viewContext.localization.floatingIpAddress ++ " " ++ sharedModel.viewContext.localization.floatingIpAddress)
                            ErrorCrit
                            Nothing
                        )
                        ("Could not determine external network for "
                            ++ sharedModel.viewContext.localization.floatingIpAddress
                        )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Just net ->
                    ( outerModel, Rest.Neutron.requestCreateFloatingIp project net Nothing maybeIp False )
                        |> mapToOuterMsg

        RequestDeleteShare shareUuid ->
            case project.endpoints.manila of
                Just manilaUrl ->
                    let
                        newProject =
                            { project
                                | shares =
                                    let
                                        newShares =
                                            project.shares
                                                |> RDPP.withDefault []
                                                |> List.filter (\s -> s.uuid /= shareUuid)
                                    in
                                    RDPP.RemoteDataPlusPlus
                                        (RDPP.DoHave newShares sharedModel.clientCurrentTime)
                                        (RDPP.NotLoading Nothing)
                            }
                    in
                    ( { outerModel | sharedModel = GetterSetters.modelUpdateProject sharedModel newProject }, OSShares.requestDeleteShare project manilaUrl shareUuid )
                        |> mapToOuterMsg

                Nothing ->
                    ( outerModel, Cmd.none )

        RequestDeleteFloatingIp errorContext floatingIpAddress ->
            ( outerModel, Rest.Neutron.requestDeleteFloatingIp project errorContext floatingIpAddress )
                |> mapToOuterMsg

        RequestAssignFloatingIp port_ floatingIpUuid ->
            let
                setViewCmd =
                    Route.pushUrl sharedModel.viewContext
                        (Route.ProjectRoute (GetterSetters.projectIdentifier project) <| Route.FloatingIpList)
            in
            ( outerModel
            , Cmd.batch
                [ setViewCmd
                , Cmd.map SharedMsg <| Rest.Neutron.requestAssignFloatingIp project port_ floatingIpUuid
                ]
            )

        RequestUnassignFloatingIp floatingIpUuid ->
            let
                -- Remove any application-provisioned DNS record sets for the server's floating IP association. (#1081)
                deleteRecordSetCmds =
                    GetterSetters.floatingIpLookup project floatingIpUuid
                        |> Maybe.andThen (GetterSetters.getFloatingIpServer project)
                        |> Maybe.andThen
                            (\server ->
                                Helpers.sanitizeHostname server.osProps.name
                                    |> Maybe.map
                                        (\hostname ->
                                            GetterSetters.getServerDnsRecordSets project server.osProps.uuid
                                                |> List.filter (\{ name, zone_name } -> hostname ++ "." ++ zone_name == name)
                                        )
                            )
                        |> Maybe.withDefault []
                        |> List.map (Rest.Designate.requestDeleteRecordSet ErrorDebug project)
            in
            ( outerModel, Cmd.batch <| Rest.Neutron.requestUnassignFloatingIp project floatingIpUuid :: deleteRecordSetCmds )
                |> mapToOuterMsg

        ReceiveImages images ->
            Rest.Glance.receiveImages sharedModel project images
                |> mapToOuterMsg
                |> mapToOuterModel outerModel
                |> pipelineCmdOuterModelMsg (updateUnderlying (ServerCreateMsg Page.ServerCreate.GotFlavorsImagesOrVolumeQuota))

        ReceiveImageVisibilityChange imageUuid visibility ->
            let
                imageTransformer : OSTypes.Image -> OSTypes.Image
                imageTransformer image =
                    if image.uuid == imageUuid then
                        { image | uuid = imageUuid, visibility = visibility }

                    else
                        image

                projectTransformer : Project -> Project
                projectTransformer =
                    GetterSetters.updateProjectWithTransformer imageTransformer
            in
            ( { outerModel | sharedModel = GetterSetters.updateSharedModelWithTransformer projectTransformer outerModel.sharedModel }, Cmd.none )

        RequestDeleteServers serverUuidsToDelete ->
            let
                applyDelete : OSTypes.ServerUuid -> ( Project, Cmd SharedMsg ) -> ( Project, Cmd SharedMsg )
                applyDelete serverUuid projCmdTuple =
                    let
                        ( delServerProj, delServerCmd ) =
                            -- TODO: Take a delete / retain floating IPs parameter.
                            requestDeleteServer (Tuple.first projCmdTuple) serverUuid False
                    in
                    ( delServerProj, Cmd.batch [ Tuple.second projCmdTuple, delServerCmd ] )

                ( newProject, cmd ) =
                    List.foldl
                        applyDelete
                        ( project, Cmd.none )
                        serverUuidsToDelete
            in
            ( GetterSetters.modelUpdateProject sharedModel newProject
            , cmd
            )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        RequestShelveServers serverUuidsToShelve { deleteFloatingIps } ->
            let
                applyShelve : OSTypes.ServerUuid -> ( Project, Cmd SharedMsg ) -> ( Project, Cmd SharedMsg )
                applyShelve serverUuid ( accProj, accCmd ) =
                    case GetterSetters.serverLookup accProj serverUuid of
                        Just server ->
                            let
                                ( actionProj, actionCmd ) =
                                    requestShelveServer accProj server { deleteFloatingIps = deleteFloatingIps }
                            in
                            ( actionProj, Cmd.batch [ accCmd, actionCmd ] )

                        Nothing ->
                            ( accProj, accCmd )

                ( newProject, cmd ) =
                    List.foldl
                        applyShelve
                        ( project, Cmd.none )
                        serverUuidsToShelve
            in
            ( GetterSetters.modelUpdateProject sharedModel newProject
            , cmd
            )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        RequestServerActions serverActions ->
            let
                applyAction : ( OSTypes.ServerUuid, ServerActions.ServerAction ) -> ( Project, Cmd SharedMsg ) -> ( Project, Cmd SharedMsg )
                applyAction ( serverUuid, action ) ( accProj, accCmd ) =
                    case GetterSetters.serverLookup accProj serverUuid of
                        Just server ->
                            let
                                ( actionProj, actionCmd ) =
                                    requestServerAction accProj server action
                            in
                            ( actionProj, Cmd.batch [ accCmd, actionCmd ] )

                        Nothing ->
                            ( accProj, accCmd )

                ( newProject, cmd ) =
                    List.foldl
                        applyAction
                        ( project, Cmd.none )
                        serverActions
            in
            ( GetterSetters.modelUpdateProject sharedModel newProject
            , cmd
            )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveServers errorContext result ->
            case result of
                Ok servers ->
                    Rest.Nova.receiveServers sharedModel project servers
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err e ->
                    let
                        newProject =
                            { project
                                | servers =
                                    RDPP.setNotLoading (Just ( e, sharedModel.clientCurrentTime )) project.servers
                            }

                        newSharedModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newSharedModel errorContext e
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveServer interactionLevel serverUuid errorContext result ->
            case result of
                Ok server ->
                    let
                        shouldRefreshQuota =
                            shouldRefreshQuotaOnTargetStatus
                                (GetterSetters.getServerExoActions project serverUuid)
                                server.details.openstackStatus

                        ( newProject, cmd ) =
                            Rest.Nova.receiveServer sharedModel project interactionLevel server

                        newSharedModel =
                            GetterSetters.modelUpdateProject sharedModel newProject

                        -- Is this the first time we're receiving this server in the model?
                        isNewServer =
                            GetterSetters.serverLookup project serverUuid == Nothing

                        ( newerSharedModel, newCmd ) =
                            if isNewServer then
                                ( newSharedModel, cmd )
                                    -- If the server has loaded for the first time, we may need additional information.
                                    -- e.g. When refreshing the server detail page.
                                    |> Helpers.pipelineCmd (ApiModelHelpers.requestServerImageIfNotFound newProject serverUuid)

                            else
                                ( newSharedModel, cmd )

                        ( newestSharedModel, newestCmd ) =
                            if shouldRefreshQuota then
                                ( newerSharedModel, newCmd )
                                    |> Helpers.pipelineCmd
                                        (ApiModelHelpers.requestComputeQuotaAndProjectUsages (GetterSetters.projectIdentifier project))

                            else
                                ( newerSharedModel, newCmd )
                    in
                    ( newestSharedModel, newestCmd )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpErrorWithBody ->
                    let
                        httpError =
                            httpErrorWithBody.error

                        non404 =
                            case GetterSetters.serverLookup project serverUuid of
                                Nothing ->
                                    -- Server not in project, may have been deleted, ignoring this error
                                    ( outerModel, Cmd.none )

                                Just server ->
                                    -- Reset receivedTime and loadingSeparately
                                    let
                                        oldExoProps =
                                            server.exoProps

                                        newExoProps =
                                            { oldExoProps
                                                | receivedTime = Nothing
                                                , loadingSeparately = False
                                            }

                                        newServer =
                                            { server | exoProps = newExoProps }

                                        newProject =
                                            GetterSetters.projectUpdateServer project newServer

                                        newSharedModel =
                                            GetterSetters.modelUpdateProject sharedModel newProject
                                    in
                                    processProjectSynchronousApiError newSharedModel errorContext httpErrorWithBody
                                        |> mapToOuterMsg
                                        |> mapToOuterModel outerModel
                    in
                    case httpError of
                        Http.BadStatus code ->
                            if code == 404 then
                                let
                                    newErrorContext =
                                        { errorContext
                                            | level = Error.ErrorDebug
                                            , actionContext =
                                                errorContext.actionContext
                                                    ++ " -- 404 means the "
                                                    ++ sharedModel.viewContext.localization.virtualComputer
                                                    ++ " may have been deleted"
                                        }

                                    -- Get the deletion flag before we remove the server.
                                    deletionAttempted =
                                        GetterSetters.serverLookup project serverUuid
                                            |> Maybe.map (\s -> s.exoProps.deletionAttempted)
                                            |> Maybe.withDefault False

                                    ( newSharedModel, quotaCmd ) =
                                        -- Deletion seemingly succeeded, so refresh quotas.
                                        if deletionAttempted then
                                            ( sharedModel, Cmd.none )
                                                |> Helpers.pipelineCmd (ApiModelHelpers.requestComputeQuota (GetterSetters.projectIdentifier project))
                                                |> Helpers.pipelineCmd
                                                    (ApiModelHelpers.requestProjectUsages (GetterSetters.projectIdentifier project))

                                        else
                                            ( sharedModel, Cmd.none )

                                    newProject =
                                        let
                                            updatedProject =
                                                -- The new shared model has loading states on the project.
                                                GetterSetters.projectLookup newSharedModel (GetterSetters.projectIdentifier project)
                                                    |> Maybe.withDefault project
                                        in
                                        GetterSetters.projectDeleteServer updatedProject serverUuid

                                    newerSharedModel =
                                        GetterSetters.modelUpdateProject newSharedModel newProject

                                    ( newestSharedModel, errCmd ) =
                                        processProjectSynchronousApiError newerSharedModel newErrorContext httpErrorWithBody
                                in
                                ( newestSharedModel, Cmd.batch [ errCmd, quotaCmd ] )
                                    |> mapToOuterMsg
                                    |> mapToOuterModel outerModel

                            else
                                non404

                        _ ->
                            non404

        ReceiveServerEvents serverId errorContext result ->
            case result of
                Ok serverEvents ->
                    let
                        newProject =
                            { project
                                | serverEvents =
                                    Dict.update serverId
                                        (\_ ->
                                            Just
                                                (RDPP.RemoteDataPlusPlus
                                                    (RDPP.DoHave serverEvents sharedModel.clientCurrentTime)
                                                    (RDPP.NotLoading Nothing)
                                                )
                                        )
                                        project.serverEvents
                            }
                    in
                    ( GetterSetters.modelUpdateProject sharedModel newProject
                    , Cmd.none
                    )
                        |> mapToOuterModel outerModel

                Err httpErrorWithBody ->
                    processProjectSynchronousApiError sharedModel errorContext httpErrorWithBody
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveUserRequestedConsoleLog serverId errorContext result ->
            let
                newViewState =
                    case outerModel.viewState of
                        ProjectView projectId (ServerConsoleLog pageModel) ->
                            if pageModel.serverUuid == serverId then
                                ProjectView projectId <|
                                    ServerConsoleLog <|
                                        Page.ServerConsoleLog.receiveConsoleLog
                                            result
                                            sharedModel.clientCurrentTime
                                            pageModel

                            else
                                outerModel.viewState

                        _ ->
                            outerModel.viewState

                newOuterModel =
                    { outerModel | viewState = newViewState }
            in
            case result of
                Ok _ ->
                    ( newOuterModel, Cmd.none )

                Err httpErrorWithBody ->
                    processProjectSynchronousApiError sharedModel errorContext httpErrorWithBody
                        |> mapToOuterMsg
                        |> mapToOuterModel newOuterModel

        ReceiveServerSecurityGroups serverId errorContext result ->
            case result of
                Ok serverSecurityGroups ->
                    let
                        securityGroups =
                            RDPP.RemoteDataPlusPlus
                                (RDPP.DoHave serverSecurityGroups sharedModel.clientCurrentTime)
                                (RDPP.NotLoading Nothing)

                        newProject =
                            GetterSetters.projectUpsertServerSecurityGroups project serverId securityGroups
                    in
                    ( GetterSetters.modelUpdateProject sharedModel newProject
                    , Cmd.none
                    )
                        |> mapToOuterModel outerModel
                        -- Make the page aware of the shared msg.
                        |> pipelineCmdOuterModelMsg (updateUnderlying (ServerSecurityGroupsMsg <| Page.ServerSecurityGroups.GotServerSecurityGroups serverId))

                Err httpErrorWithBody ->
                    processProjectSynchronousApiError sharedModel errorContext httpErrorWithBody
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveServerVolumeAttachments serverId errorContext result ->
            case result of
                Ok serverVolumeAttachments ->
                    let
                        newProject =
                            GetterSetters.projectUpsertServerVolumeAttachments project
                                serverId
                                (RDPP.RemoteDataPlusPlus
                                    (RDPP.DoHave serverVolumeAttachments sharedModel.clientCurrentTime)
                                    (RDPP.NotLoading Nothing)
                                )

                        -- Get the server's pending actions.
                        pendingServerVolumeActions =
                            GetterSetters.getServerVolumeActions newProject serverId

                        -- For each server volume action, check whether it can be resolved.
                        resolvedServerVolumeActions =
                            pendingServerVolumeActions
                                |> List.filterMap
                                    (\action ->
                                        case action.action of
                                            ServerVolumeActions.AttachVolume volumeUuid ->
                                                -- A volume we expected to attach is now present.
                                                if List.any (\attachment -> attachment.volumeUuid == volumeUuid) serverVolumeAttachments then
                                                    Just action

                                                else
                                                    -- TODO: Check whether the volume is in a transition state. If not, clean this up.
                                                    Nothing

                                            ServerVolumeActions.DetachVolume volumeUuid ->
                                                -- A volume we expected to detach is now gone.
                                                if not (List.any (\attachment -> attachment.volumeUuid == volumeUuid) serverVolumeAttachments) then
                                                    Just action

                                                else
                                                    -- TODO: Check whether the volume is in a transition state. If not, clean this up.
                                                    Nothing
                                    )

                        -- Clear the resolved server volume actions.
                        newerProject =
                            List.foldl
                                (\action accProject ->
                                    GetterSetters.projectDeleteServerVolumeAction accProject serverId action
                                )
                                newProject
                                resolvedServerVolumeActions
                    in
                    ( GetterSetters.modelUpdateProject sharedModel newerProject
                    , Cmd.none
                    )
                        |> mapToOuterModel outerModel

                Err httpErrorWithBody ->
                    processProjectSynchronousApiError sharedModel errorContext httpErrorWithBody
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveFlavors flavors ->
            Rest.Nova.receiveFlavors sharedModel project flavors
                |> (if RDPP.withDefault [] project.flavors == flavors then
                        identity

                    else
                        -- Report custom resource-flavor config problems once/with changes.
                        logCustomResourceConfigProblems project flavors
                   )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel
                |> pipelineCmdOuterModelMsg (updateUnderlying (ServerCreateMsg Page.ServerCreate.GotFlavorsImagesOrVolumeQuota))

        ReceiveKeypairs errorContext result ->
            case result of
                Ok keypairs ->
                    Rest.Nova.receiveKeypairs sharedModel project keypairs
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel
                        -- Make the page aware of the shared msg.
                        |> pipelineCmdOuterModelMsg (updateUnderlying (ServerCreateMsg Page.ServerCreate.GotKeypairs))

                Err e ->
                    let
                        newProject =
                            { project
                                | keypairs =
                                    RDPP.setNotLoading
                                        (Just ( e, sharedModel.clientCurrentTime ))
                                        project.keypairs
                            }

                        newSharedModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newSharedModel errorContext e
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        RequestCreateKeypair keypairName publicKey ->
            ( outerModel, Rest.Nova.requestCreateKeypair project keypairName publicKey )
                |> mapToOuterMsg

        ReceiveCreateKeypair errorContext result ->
            case result of
                Ok keypair ->
                    let
                        newProject =
                            GetterSetters.projectUpdateKeypair sharedModel project keypair

                        newSharedModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    case State.Navigation.keypairUploadReturn outerModel.viewState (GetterSetters.projectIdentifier project) keypair.name of
                        Just returnRoute ->
                            let
                                -- Build the form now and give it its own URL, which leaves out the defaults the
                                -- return route may carry, so the form recognises the URL change as its own echo
                                -- and keeps the confirmation of the upload.
                                ( returnedOuterModel, buildCmd ) =
                                    ViewStateHelpers.buildPage returnRoute newSharedModel outerModel

                                confirmedViewState =
                                    State.Navigation.confirmKeypairUpload keypair.name returnedOuterModel.viewState
                            in
                            ( { returnedOuterModel | viewState = confirmedViewState }
                            , Cmd.batch
                                [ buildCmd

                                -- Replace the finished upload page, so Back leaves the form rather than revisiting it.
                                , Route.replaceUrl sharedModel.viewContext
                                    (State.Navigation.viewStateToRoute confirmedViewState |> Maybe.withDefault returnRoute)
                                ]
                            )

                        Nothing ->
                            ( { outerModel | sharedModel = newSharedModel }
                            , Route.pushUrl sharedModel.viewContext (Route.ProjectRoute (GetterSetters.projectIdentifier project) Route.KeypairList)
                            )

                Err e ->
                    let
                        newProject =
                            { project | keypairs = RDPP.setNotLoading (Just ( e, sharedModel.clientCurrentTime )) project.keypairs }

                        newSharedModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newSharedModel errorContext e
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        RequestDeleteKeypair keypairId ->
            ( outerModel, Rest.Nova.requestDeleteKeypair project keypairId )
                |> mapToOuterMsg

        ReceiveDeleteKeypair errorContext keypairName result ->
            case result of
                Err httpError ->
                    processProjectStringError sharedModel errorContext (Helpers.httpErrorToString httpError)
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Ok () ->
                    let
                        newKeypairs =
                            case project.keypairs.data of
                                RDPP.DoHave keypairs _ ->
                                    RDPP.setData
                                        (RDPP.DoHave (List.filter (\k -> k.name /= keypairName) keypairs) sharedModel.clientCurrentTime)
                                        project.keypairs

                                _ ->
                                    project.keypairs

                        newProject =
                            { project | keypairs = newKeypairs }

                        newSharedModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    ( newSharedModel, Cmd.none )
                        |> mapToOuterModel outerModel

        ReceiveCreateServer errorContext result ->
            case result of
                Ok _ ->
                    let
                        newRoute =
                            Route.ProjectRoute
                                (GetterSetters.projectIdentifier project)
                                Route.ProjectOverview

                        ( newSharedModel, newCmd ) =
                            ( sharedModel, Cmd.none )
                                |> Helpers.pipelineCmd
                                    (ApiModelHelpers.requestServers (GetterSetters.projectIdentifier project))
                                |> Helpers.pipelineCmd
                                    (ApiModelHelpers.requestNetworks (GetterSetters.projectIdentifier project))
                                |> Helpers.pipelineCmd
                                    (ApiModelHelpers.requestPorts (GetterSetters.projectIdentifier project))
                    in
                    ( { outerModel | sharedModel = newSharedModel }
                    , Cmd.batch
                        [ Cmd.map SharedMsg newCmd
                        , Route.pushUrl sharedModel.viewContext newRoute
                        ]
                    )

                Err httpError ->
                    let
                        newOuterModel =
                            case outerModel.viewState of
                                ProjectView projectId (ServerCreate serverCreateModel) ->
                                    let
                                        newViewState =
                                            ProjectView
                                                projectId
                                                (ServerCreate { serverCreateModel | createServerAttempted = False })
                                    in
                                    { outerModel | viewState = newViewState }

                                _ ->
                                    outerModel

                        -- The quota hint is misleading for anything other than a quota error
                        newErrorContext =
                            if OpenStack.Error.isQuotaError httpError.body then
                                errorContext

                            else
                                { errorContext | recoveryHint = Nothing }
                    in
                    processProjectSynchronousApiError sharedModel newErrorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel newOuterModel

        ReceiveNetworks errorContext result ->
            case result of
                Ok networks ->
                    let
                        newProject =
                            Rest.Neutron.receiveNetworks sharedModel project networks

                        newSharedModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    ( newSharedModel, Cmd.none )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel
                        |> pipelineCmdOuterModelMsg (updateUnderlying (ServerCreateMsg <| Page.ServerCreate.GotNetworks))

                Err httpError ->
                    let
                        newProject =
                            { project
                                | networks =
                                    RDPP.setNotLoading
                                        (Just ( httpError, sharedModel.clientCurrentTime ))
                                        project.networks
                            }

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveAutoAllocatedNetwork errorContext result ->
            let
                newProject =
                    case result of
                        Ok netUuid ->
                            { project
                                | autoAllocatedNetworkUuid =
                                    RDPP.RemoteDataPlusPlus
                                        (RDPP.DoHave netUuid sharedModel.clientCurrentTime)
                                        (RDPP.NotLoading Nothing)
                            }

                        Err httpError ->
                            { project
                                | autoAllocatedNetworkUuid =
                                    RDPP.RemoteDataPlusPlus
                                        project.autoAllocatedNetworkUuid.data
                                        (RDPP.NotLoading
                                            (Just
                                                ( httpError
                                                , sharedModel.clientCurrentTime
                                                )
                                            )
                                        )
                            }

                newSharedModel =
                    GetterSetters.modelUpdateProject
                        sharedModel
                        newProject

                ( newNewSharedModel, newCmd ) =
                    case result of
                        Ok _ ->
                            ApiModelHelpers.requestNetworks (GetterSetters.projectIdentifier project) newSharedModel

                        Err httpError ->
                            processProjectSynchronousApiError newSharedModel errorContext httpError
                                |> Helpers.pipelineCmd (ApiModelHelpers.requestNetworks (GetterSetters.projectIdentifier project))

                ( newOuterModel, underlyingCmd ) =
                    case Helpers.newServerNetworkOptions newProject of
                        AutoSelectedNetwork netUuid ->
                            updateUnderlying
                                (ServerCreateMsg <| Page.ServerCreate.GotAutoAllocatedNetwork netUuid)
                                { outerModel | sharedModel = newNewSharedModel }

                        _ ->
                            ( { outerModel | sharedModel = newNewSharedModel }, Cmd.none )
            in
            ( newOuterModel, Cmd.batch [ Cmd.map SharedMsg newCmd, underlyingCmd ] )

        ReceiveFloatingIps ips ->
            Rest.Neutron.receiveFloatingIps sharedModel project ips
                |> mapToOuterMsg
                |> mapToOuterModel outerModel
                |> pipelineCmdOuterModelMsg (updateUnderlying (ServerCreateMsg Page.ServerCreate.GotFloatingIps))

        ReceivePorts errorContext result ->
            case result of
                Ok ports ->
                    let
                        newProject =
                            { project
                                | ports =
                                    RDPP.RemoteDataPlusPlus
                                        (RDPP.DoHave ports sharedModel.clientCurrentTime)
                                        (RDPP.NotLoading Nothing)
                            }
                    in
                    ( GetterSetters.modelUpdateProject sharedModel newProject, Cmd.none )
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        oldPortsData =
                            project.ports.data

                        newProject =
                            { project
                                | ports =
                                    RDPP.RemoteDataPlusPlus
                                        oldPortsData
                                        (RDPP.NotLoading (Just ( httpError, sharedModel.clientCurrentTime )))
                            }

                        newSharedModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newSharedModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveCreateProjectFloatingIp errorContext result ->
            case result of
                Ok ip ->
                    Rest.Neutron.receiveCreateFloatingIp sharedModel project Nothing ip
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpErrorWithBody ->
                    processProjectSynchronousApiError sharedModel errorContext httpErrorWithBody
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveDeleteFloatingIp uuid ->
            Rest.Neutron.receiveDeleteFloatingIp sharedModel project uuid
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveUnassignFloatingIp floatingIp ->
            let
                newProject =
                    processNewFloatingIp sharedModel.clientCurrentTime project floatingIp
            in
            ( GetterSetters.modelUpdateProject sharedModel newProject, Cmd.none )
                |> mapToOuterModel outerModel

        ReceiveSecurityGroups errorContext result ->
            case result of
                Ok groups ->
                    let
                        newProject =
                            GetterSetters.projectUpdateSecurityGroupCreationOverQuota
                                { project
                                    | securityGroups =
                                        RDPP.RemoteDataPlusPlus
                                            (RDPP.DoHave groups sharedModel.clientCurrentTime)
                                            (RDPP.NotLoading Nothing)
                                }
                                (GetterSetters.projectDefaultSecurityGroup sharedModel.viewContext project).name
                                groups

                        -- Are there updates to the default security group?
                        ( newerProject, prospectiveCmds ) =
                            Rest.Neutron.ensureDefaultSecurityGroup sharedModel.viewContext newProject groups

                        newSharedModel =
                            GetterSetters.modelUpdateProject sharedModel newerProject

                        -- Before we make updates, get a resource lock so that no other tabs or threads can make them at the same time.
                        requestWebLockCmd =
                            if List.isEmpty prospectiveCmds then
                                Cmd.none

                            else
                                Ports.requestWebLock <| Helpers.WebLock.webLockToResourceId <| Helpers.WebLock.ProjectMsg (GetterSetters.projectIdentifier project) EnsureDefaultSecurityGroup
                    in
                    ( newSharedModel, requestWebLockCmd )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel
                        -- Make the page aware of the shared msg.
                        |> pipelineCmdOuterModelMsg (updateUnderlying (ServerCreateMsg <| Page.ServerCreate.GotSecurityGroups groups))

                Err httpError ->
                    let
                        oldSecurityGroups =
                            project.securityGroups.data

                        newProject =
                            { project | securityGroups = RDPP.RemoteDataPlusPlus oldSecurityGroups (RDPP.NotLoading (Just ( httpError, sharedModel.clientCurrentTime ))) }

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        RequestCreateSecurityGroup securityGroupTemplate maybeServerUuid ->
            let
                newProject =
                    -- We don't have a security group uuid yet. Once it's created, we'll swap it out.
                    GetterSetters.projectUpsertSecurityGroupActions project
                        (SecurityGroupActions.NewGroup securityGroupTemplate.name)
                        (\actions ->
                            { actions
                                | pendingCreation = True

                                -- Should we link this to a server once it's created?
                                , pendingServerLinkage =
                                    maybeServerUuid
                            }
                        )

                newModel =
                    GetterSetters.modelUpdateProject sharedModel newProject
            in
            ( newModel, Rest.Neutron.requestCreateSecurityGroup project securityGroupTemplate )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveCreateSecurityGroup errorContext source template result ->
            let
                newProject =
                    -- Before creation we only had a security group name. Now we can swap it out for the uuid.
                    GetterSetters.projectDeleteSecurityGroupActions project (SecurityGroupActions.NewGroup template.name)

                isDefaultSecurityGroup =
                    source == SecurityGroupActions.AutomaticDefaultGroup

                releaseWebLockCmd =
                    -- Were we creating the default security group?
                    -- If so, we need to release the web lock.
                    if isDefaultSecurityGroup then
                        Ports.releaseWebLock <| Helpers.WebLock.webLockToResourceId <| Helpers.WebLock.ProjectMsg (GetterSetters.projectIdentifier project) EnsureDefaultSecurityGroup

                    else
                        Cmd.none
            in
            case result of
                Ok group ->
                    let
                        tagCreatorCmd =
                            Rest.Neutron.requestUpdateSecurityGroupTags project group.uuid (OSTypes.AddSecurityGroupTags [ OSTypes.securityGroupExoTags.creatorUsernamePrefix ++ project.auth.user.name ])

                        pendingServerLinkage =
                            -- Should we link this group to a server now that it's created?
                            -- If so, get the pending linkage from the previous project state.
                            GetterSetters.getSecurityGroupActions project (SecurityGroupActions.NewGroup template.name)
                                |> Maybe.andThen .pendingServerLinkage

                        groupProject =
                            GetterSetters.projectUpdateSecurityGroup newProject group

                        ( rulesProject, ruleCmds ) =
                            Rest.Neutron.requestCreatedSecurityGroupRules source groupProject group template.rules

                        newerProject =
                            GetterSetters.projectUpdateSecurityGroupActionsIfExists rulesProject
                                (SecurityGroupActions.ExtantGroup group.uuid)
                                (\actions -> { actions | pendingServerLinkage = pendingServerLinkage })

                        newSharedModel =
                            GetterSetters.modelUpdateProject sharedModel newerProject

                        newerCmd =
                            Cmd.batch
                                [ Cmd.batch ruleCmds
                                , pendingServerLinkage
                                    |> Maybe.map
                                        (\serverUuid ->
                                            Rest.Nova.requestUpdateServerSecurityGroup project serverUuid <|
                                                OSTypes.AddServerSecurityGroup
                                                    { uuid = group.uuid
                                                    , name = group.name
                                                    }
                                        )
                                    |> Maybe.withDefault Cmd.none
                                , if List.isEmpty ruleCmds then
                                    releaseWebLockCmd

                                  else
                                    Cmd.none
                                , tagCreatorCmd
                                ]
                    in
                    ( newSharedModel, newerCmd )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel
                        -- Make the form aware of the shared msg.
                        |> pipelineCmdOuterModelMsg (updateUnderlying (ServerSecurityGroupsMsg <| Page.ServerSecurityGroups.SecurityGroupFormMsg <| Page.SecurityGroupForm.GotCreateSecurityGroupResult template result))

                Err httpError ->
                    let
                        newerProject =
                            if isDefaultSecurityGroup then
                                -- Remember a full quota, so that new servers can use the project's own `default` group instead.
                                GetterSetters.projectSetSecurityGroupCreationError project template.name httpError

                            else
                                newProject

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newerProject

                        newErrorContext =
                            if isDefaultSecurityGroup && OpenStack.Error.isNeutronOverQuotaError httpError.body then
                                -- Creation is retried on every poll, so log a full quota rather than toasting it each time.
                                { errorContext | level = ErrorDebug }

                            else
                                errorContext

                        isUnconfirmedOverQuota =
                            Maybe.map .creationOverQuota (GetterSetters.getSecurityGroupActions newerProject (SecurityGroupActions.NewGroup template.name))
                                == Just SecurityGroupActions.OverQuotaUnconfirmed

                        ( newSharedModel, errorCmd ) =
                            processProjectSynchronousApiError newModel newErrorContext httpError
                                |> (if isUnconfirmedOverQuota then
                                        -- Another client may have just created the group with the last of the quota, so list the groups again to tell.
                                        -- Not after a retry's refusal, since that listing would retry the creation once more, and so on.
                                        Helpers.pipelineCmd (ApiModelHelpers.requestSecurityGroups (GetterSetters.projectIdentifier project))

                                    else
                                        identity
                                   )
                    in
                    ( newSharedModel, Cmd.batch [ errorCmd, releaseWebLockCmd ] )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel
                        -- Make the form aware of the shared msg.
                        |> pipelineCmdOuterModelMsg (updateUnderlying (ServerSecurityGroupsMsg <| Page.ServerSecurityGroups.SecurityGroupFormMsg <| Page.SecurityGroupForm.GotCreateSecurityGroupResult template result))

        ReceiveCreateSecurityGroupRule errorContext securityGroupUuid result ->
            let
                pendingRulesChanges =
                    GetterSetters.getSecurityGroupActions project (SecurityGroupActions.ExtantGroup securityGroupUuid)
                        |> Maybe.map .pendingRuleChanges
                        |> Maybe.withDefault SecurityGroupActions.initPendingRulesChanges

                newPendingRulesChanges =
                    { pendingRulesChanges
                        | creations = pendingRulesChanges.creations - 1
                    }

                maybeSecurityGroup =
                    GetterSetters.securityGroupLookup project securityGroupUuid

                noMoreChanges =
                    newPendingRulesChanges.creations == 0 && newPendingRulesChanges.deletions == 0

                isDefaultSecurityGroup =
                    maybeSecurityGroup
                        |> Maybe.map (GetterSetters.isDefaultSecurityGroup sharedModel.viewContext project)
                        |> Maybe.withDefault False

                releaseWebLockCmd =
                    -- If we were updating the default security group rules, release the web lock if all changes are done.
                    if isDefaultSecurityGroup && noMoreChanges then
                        Ports.releaseWebLock <| Helpers.WebLock.webLockToResourceId <| Helpers.WebLock.ProjectMsg (GetterSetters.projectIdentifier project) EnsureDefaultSecurityGroup

                    else
                        Cmd.none
            in
            case result of
                Ok rule ->
                    let
                        newProject =
                            GetterSetters.projectUpdateSecurityGroupActionsIfExists project
                                (SecurityGroupActions.ExtantGroup securityGroupUuid)
                                (\actions -> { actions | pendingRuleChanges = newPendingRulesChanges })

                        newerProject =
                            GetterSetters.projectAddSecurityGroupRule
                                newProject
                                securityGroupUuid
                                rule

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newerProject
                    in
                    ( newModel, releaseWebLockCmd )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        error =
                            Decode.decodeString
                                (Decode.field (OpenStack.Error.fieldForErrorDomain OpenStack.Error.NeutronError) Rest.Neutron.neutronErrorDecoder)
                                httpError.body

                        errorMessage =
                            case error of
                                Ok neutronError ->
                                    neutronError.message

                                Err _ ->
                                    httpError.body

                        newProject =
                            GetterSetters.projectUpdateSecurityGroupActionsIfExists project
                                (SecurityGroupActions.ExtantGroup securityGroupUuid)
                                (\actions ->
                                    { actions
                                        | pendingRuleChanges =
                                            { newPendingRulesChanges
                                                | errors = errorMessage :: actions.pendingRuleChanges.errors
                                            }
                                    }
                                )

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject

                        ( newSharedModel, errorCmd ) =
                            processProjectSynchronousApiError newModel errorContext httpError
                    in
                    ( newSharedModel, Cmd.batch [ errorCmd, releaseWebLockCmd ] )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveDeleteSecurityGroupRule errorContext ( securityGroupUuid, ruleUuid ) replacement result ->
            let
                pendingRulesChanges =
                    GetterSetters.getSecurityGroupActions project (SecurityGroupActions.ExtantGroup securityGroupUuid)
                        |> Maybe.map .pendingRuleChanges
                        |> Maybe.withDefault SecurityGroupActions.initPendingRulesChanges

                newPendingRulesChanges =
                    { pendingRulesChanges
                        | deletions = pendingRulesChanges.deletions - 1
                        , creations =
                            case ( result, replacement ) of
                                ( Err _, Just _ ) ->
                                    -- A failed delete cancels its queued replacement.
                                    pendingRulesChanges.creations - 1

                                _ ->
                                    pendingRulesChanges.creations
                    }

                maybeSecurityGroup =
                    GetterSetters.securityGroupLookup project securityGroupUuid

                noMoreChanges =
                    newPendingRulesChanges.creations == 0 && newPendingRulesChanges.deletions == 0

                isDefaultSecurityGroup =
                    maybeSecurityGroup
                        |> Maybe.map (GetterSetters.isDefaultSecurityGroup sharedModel.viewContext project)
                        |> Maybe.withDefault False

                releaseWebLockCmd =
                    -- If we were updating the default security group rules, release the web lock if all changes are done.
                    if isDefaultSecurityGroup && noMoreChanges then
                        Ports.releaseWebLock <| Helpers.WebLock.webLockToResourceId <| Helpers.WebLock.ProjectMsg (GetterSetters.projectIdentifier project) EnsureDefaultSecurityGroup

                    else
                        Cmd.none
            in
            case result of
                Ok () ->
                    let
                        newProject =
                            GetterSetters.projectUpdateSecurityGroupActionsIfExists project
                                (SecurityGroupActions.ExtantGroup securityGroupUuid)
                                (\actions -> { actions | pendingRuleChanges = newPendingRulesChanges })

                        newerProject =
                            GetterSetters.projectDeleteSecurityGroupRule
                                newProject
                                securityGroupUuid
                                ruleUuid

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newerProject
                    in
                    ( newModel
                    , Cmd.batch
                        [ releaseWebLockCmd
                        , replacement
                            |> Maybe.map
                                (Rest.Neutron.requestCreateSecurityGroupRule newerProject
                                    { uuid = securityGroupUuid
                                    , name = maybeSecurityGroup |> Maybe.map .name |> Maybe.withDefault securityGroupUuid
                                    }
                                )
                            |> Maybe.withDefault Cmd.none
                        ]
                    )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        errorMessage =
                            Helpers.httpErrorToString httpError

                        newProject =
                            GetterSetters.projectUpdateSecurityGroupActionsIfExists project
                                (SecurityGroupActions.ExtantGroup securityGroupUuid)
                                (\actions ->
                                    { actions
                                        | pendingRuleChanges =
                                            { newPendingRulesChanges
                                                | errors = errorMessage :: actions.pendingRuleChanges.errors
                                            }
                                    }
                                )

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject

                        ( newSharedModel, errorCmd ) =
                            processProjectStringError newModel errorContext errorMessage
                    in
                    ( newSharedModel, Cmd.batch [ errorCmd, releaseWebLockCmd ] )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        RequestDeleteSecurityGroup securityGroup ->
            let
                securityGroupUuid =
                    securityGroup.uuid

                serversAffected =
                    GetterSetters.serversForSecurityGroup project securityGroupUuid
                        |> .servers

                numberOfServers =
                    List.length serversAffected

                updatedProject =
                    GetterSetters.projectUpsertSecurityGroupActions project
                        (SecurityGroupActions.ExtantGroup securityGroupUuid)
                        (\action ->
                            { action
                                | pendingDeletion = True

                                -- Track the number of servers to unlink.
                                , pendingServerChanges = { updates = numberOfServers, errors = [] }
                            }
                        )

                ( newProject, newCmds ) =
                    -- First unlink any servers from the security group we want to delete.
                    serversAffected
                        |> List.foldl
                            (\server ( proj, cmds ) ->
                                let
                                    ( nextProject, nextCmd ) =
                                        marshalServerActionRequestQueue
                                            proj
                                            server.osProps.uuid
                                            [ OSTypes.RemoveServerSecurityGroup
                                                { uuid = securityGroup.uuid
                                                , name = securityGroup.name
                                                }
                                            ]
                                in
                                ( nextProject, cmds ++ [ nextCmd ] )
                            )
                            ( updatedProject, [] )

                newModel =
                    GetterSetters.modelUpdateProject sharedModel newProject
            in
            ( newModel
            , Cmd.batch <|
                newCmds
                    ++ (if numberOfServers == 0 then
                            -- We don't have any servers to unlink, so we can delete the security group immediately.
                            [ Rest.Neutron.requestDeleteSecurityGroup project securityGroup.uuid ]

                        else
                            [ Cmd.none ]
                       )
            )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveDeleteSecurityGroup errorContext securityGroupUuid result ->
            let
                newProject =
                    GetterSetters.projectDeleteSecurityGroupActions project (SecurityGroupActions.ExtantGroup securityGroupUuid)
            in
            case result of
                Ok () ->
                    let
                        newerProject =
                            GetterSetters.projectDeleteSecurityGroup newProject securityGroupUuid

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newerProject
                    in
                    ( newModel
                    , case outerModel.viewState of
                        ProjectView _ (SecurityGroupDetail pageModel) ->
                            -- If we are on the security group detail page, navigate to the security groups list.
                            if pageModel.securityGroupUuid == securityGroupUuid then
                                Route.pushUrl sharedModel.viewContext (Route.ProjectRoute (GetterSetters.projectIdentifier project) Route.SecurityGroupList)

                            else
                                Cmd.none

                        _ ->
                            Cmd.none
                    )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newModel errorContext httpError
                        |> mapToOuterMsg
                        -- TODO: Make the page aware of the shared msg.
                        |> mapToOuterModel outerModel

        RequestUpdateSecurityGroup existingSecurityGroup securityGroupUpdate ->
            let
                ( newProject, updateRuleCmds ) =
                    Rest.Neutron.requestUpdateSecurityGroupRulesAndDescriptions project existingSecurityGroup securityGroupUpdate.rules

                ( newerProject, updateSecurityGroupCmd ) =
                    Rest.Neutron.requestUpdateSecurityGroup newProject existingSecurityGroup.uuid securityGroupUpdate

                newModel =
                    GetterSetters.modelUpdateProject sharedModel newerProject
            in
            ( newModel
            , Cmd.batch <|
                -- Update the security group.
                updateSecurityGroupCmd
                    -- Update the security group rules.
                    :: updateRuleCmds
            )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveUpdateSecurityGroup errorContext securityGroupUuid result ->
            case result of
                Ok group ->
                    let
                        newProject =
                            GetterSetters.projectUpdateSecurityGroupActionsIfExists project
                                (SecurityGroupActions.ExtantGroup securityGroupUuid)
                                (\actions ->
                                    { actions
                                        | pendingSecurityGroupChanges =
                                            { updates = actions.pendingSecurityGroupChanges.updates - 1
                                            , errors = actions.pendingSecurityGroupChanges.errors
                                            }
                                    }
                                )

                        newerProject =
                            GetterSetters.projectUpdateSecurityGroup
                                newProject
                                group

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newerProject
                    in
                    ( newModel, Cmd.none )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        error =
                            Decode.decodeString
                                (Decode.field (OpenStack.Error.fieldForErrorDomain OpenStack.Error.NeutronError) Rest.Neutron.neutronErrorDecoder)
                                httpError.body

                        errorMessage =
                            case error of
                                Ok neutronError ->
                                    neutronError.message

                                Err _ ->
                                    httpError.body

                        newProject =
                            GetterSetters.projectUpdateSecurityGroupActionsIfExists project
                                (SecurityGroupActions.ExtantGroup securityGroupUuid)
                                (\actions ->
                                    { actions
                                        | pendingSecurityGroupChanges =
                                            { updates = actions.pendingSecurityGroupChanges.updates - 1
                                            , errors = errorMessage :: actions.pendingSecurityGroupChanges.errors
                                            }
                                    }
                                )

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        RequestUpdateSecurityGroupTags securityGroupUuid tagUpdate ->
            ( outerModel, Rest.Neutron.requestUpdateSecurityGroupTags project securityGroupUuid tagUpdate )
                |> mapToOuterMsg

        ReceiveUpdateSecurityGroupTags ( securityGroupUuid, tagUpdate ) ->
            let
                { data, refreshStatus } =
                    project.securityGroups

                newSecurityGroups =
                    case data of
                        -- Update tags, preserving loading/cache state of security groups.
                        RDPP.DoHave groups receivedTime ->
                            RDPP.RemoteDataPlusPlus
                                (RDPP.DoHave
                                    (List.map
                                        (\sg ->
                                            if sg.uuid == securityGroupUuid then
                                                { sg
                                                    | tags =
                                                        case tagUpdate of
                                                            OSTypes.AddSecurityGroupTags newTags ->
                                                                List.foldl
                                                                    (\newTag tags ->
                                                                        if List.member newTag tags then
                                                                            tags

                                                                        else
                                                                            newTag :: tags
                                                                    )
                                                                    sg.tags
                                                                    newTags

                                                            OSTypes.RemoveSecurityGroupTag tagToRemove ->
                                                                List.filter (\t -> t /= tagToRemove) sg.tags
                                                }

                                            else
                                                sg
                                        )
                                        groups
                                    )
                                    receivedTime
                                )
                                refreshStatus

                        _ ->
                            project.securityGroups

                newProject =
                    { project
                        | securityGroups =
                            newSecurityGroups
                    }

                newModel =
                    GetterSetters.modelUpdateProject sharedModel newProject
            in
            ( newModel, Cmd.none )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveServerAddSecurityGroup serverId errorContext serverSecurityGroup result ->
            let
                updatedProject =
                    GetterSetters.projectUpdateSecurityGroupActionsIfExists project
                        (SecurityGroupActions.ExtantGroup serverSecurityGroup.uuid)
                        (\actions ->
                            { actions
                                | pendingServerLinkage =
                                    actions.pendingServerLinkage
                                        |> Maybe.andThen
                                            (\serverUuid ->
                                                -- If this is our server, clear the pending linkage.
                                                -- Otherwise, leave it alone.
                                                if serverUuid == serverId then
                                                    Nothing

                                                else
                                                    actions.pendingServerLinkage
                                            )
                            }
                        )
            in
            case result of
                Ok _ ->
                    let
                        serverSecurityGroupsRdpp =
                            GetterSetters.getServerSecurityGroups updatedProject serverId
                    in
                    case serverSecurityGroupsRdpp.data of
                        RDPP.DoHave serverSecurityGroups receivedTime ->
                            let
                                newServerSecurityGroups =
                                    if List.member serverSecurityGroup serverSecurityGroups then
                                        serverSecurityGroups

                                    else
                                        serverSecurityGroup :: serverSecurityGroups

                                securityGroups =
                                    RDPP.RemoteDataPlusPlus
                                        (RDPP.DoHave newServerSecurityGroups receivedTime)
                                        -- don't interfere with any loading in progress
                                        serverSecurityGroupsRdpp.refreshStatus

                                newProject =
                                    GetterSetters.projectUpsertServerSecurityGroups updatedProject serverId securityGroups
                            in
                            ( GetterSetters.modelUpdateProject sharedModel newProject, Cmd.none )
                                |> mapToOuterMsg
                                |> mapToOuterModel outerModel
                                -- Make the page aware of the shared msg.
                                |> pipelineCmdOuterModelMsg (updateUnderlying (ServerSecurityGroupsMsg <| Page.ServerSecurityGroups.GotServerSecurityGroups serverId))

                        _ ->
                            ( outerModel, Cmd.none )

                Err httpError ->
                    let
                        updatedSharedModel =
                            GetterSetters.modelUpdateProject sharedModel updatedProject
                    in
                    processProjectSynchronousApiError updatedSharedModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveServerRemoveSecurityGroup serverId errorContext serverSecurityGroup result ->
            let
                -- Remove the job from the queue if it exists.
                updatedQueueProject_ =
                    GetterSetters.projectRemoveServerActionRequestJob
                        project
                        serverId
                        (ServerActionRequestQueue.RemoveServerSecurityGroup serverSecurityGroup)

                -- With that job removed, is there another one to process?
                ( updatedQueueProject, queueCmd ) =
                    marshalServerActionRequestQueue
                        updatedQueueProject_
                        serverId
                        []

                -- Even if the request failed, we want to update pending security group actions.
                updatedProject =
                    GetterSetters.projectUpdateSecurityGroupActionsIfExists updatedQueueProject
                        (SecurityGroupActions.ExtantGroup serverSecurityGroup.uuid)
                        (\actions ->
                            { actions
                                | pendingServerChanges =
                                    let
                                        pendingServerChanges =
                                            actions.pendingServerChanges
                                    in
                                    { pendingServerChanges
                                        | updates = actions.pendingServerChanges.updates - 1
                                    }
                            }
                        )

                securityGroupAction =
                    GetterSetters.getSecurityGroupActions updatedProject (SecurityGroupActions.ExtantGroup serverSecurityGroup.uuid)
                        |> Maybe.withDefault
                            SecurityGroupActions.initSecurityGroupAction

                updatedSharedModel =
                    GetterSetters.modelUpdateProject sharedModel updatedProject

                deleteCmd =
                    -- If we wanted to delete this group & all the server-security group links have been removed, we can go ahead.
                    if securityGroupAction.pendingDeletion && securityGroupAction.pendingServerChanges.updates <= 0 then
                        Rest.Neutron.requestDeleteSecurityGroup updatedProject serverSecurityGroup.uuid

                    else
                        Cmd.none
            in
            case result of
                Ok _ ->
                    let
                        serverSecurityGroupsRdpp =
                            GetterSetters.getServerSecurityGroups updatedProject serverId
                    in
                    case serverSecurityGroupsRdpp.data of
                        RDPP.DoHave serverSecurityGroups receivedTime ->
                            let
                                newServerSecurityGroups =
                                    List.filter (\sg -> sg /= serverSecurityGroup) serverSecurityGroups

                                securityGroups =
                                    RDPP.RemoteDataPlusPlus
                                        (RDPP.DoHave newServerSecurityGroups receivedTime)
                                        -- don't interfere with any loading in progress
                                        serverSecurityGroupsRdpp.refreshStatus

                                newProject =
                                    GetterSetters.projectUpsertServerSecurityGroups updatedProject serverId securityGroups
                            in
                            ( GetterSetters.modelUpdateProject updatedSharedModel newProject, Cmd.batch [ deleteCmd, queueCmd ] )
                                |> mapToOuterMsg
                                |> mapToOuterModel outerModel
                                -- Make the page aware of the shared msg.
                                |> pipelineCmdOuterModelMsg (updateUnderlying (ServerSecurityGroupsMsg <| Page.ServerSecurityGroups.GotServerSecurityGroups serverId))

                        _ ->
                            ( updatedSharedModel, Cmd.batch [ deleteCmd, queueCmd ] )
                                |> mapToOuterMsg
                                |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        ( newSharedModel, errCmd ) =
                            processProjectSynchronousApiError updatedSharedModel errorContext httpError
                    in
                    ( newSharedModel, Cmd.batch [ errCmd, deleteCmd, queueCmd ] )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveCreateShare share ->
            ( outerModel
            , Cmd.batch
                [ Route.pushUrl sharedModel.viewContext (Route.ProjectRoute (GetterSetters.projectIdentifier project) Route.ShareList)

                -- Initialise the share access rules for the new share. We expect an empty list.
                , case project.endpoints.manila of
                    Just url ->
                        OSShares.requestShareAccessRules project url share.uuid

                    Nothing ->
                        Cmd.none
                ]
            )
                |> mapToOuterMsg

        ReceiveCreateAccessRule ( shareUuid, accessRule ) ->
            let
                newProject =
                    { project
                        | shareAccessRules =
                            Dict.update shareUuid
                                (\maybeAccessRulesRDPP ->
                                    let
                                        newAccessRules =
                                            maybeAccessRulesRDPP
                                                |> Maybe.withDefault RDPP.empty
                                                |> RDPP.withDefault []
                                                |> List.filter (\rule -> rule.uuid /= accessRule.uuid)
                                                |> List.append [ accessRule ]
                                    in
                                    Just
                                        (RDPP.RemoteDataPlusPlus
                                            (RDPP.DoHave newAccessRules sharedModel.clientCurrentTime)
                                            (RDPP.NotLoading Nothing)
                                        )
                                )
                                project.shareAccessRules
                    }

                newSharedModel =
                    GetterSetters.modelUpdateProject sharedModel newProject
            in
            ( newSharedModel, Cmd.none )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveShareAccessRules ( shareUuid, accessRules ) ->
            let
                newProject =
                    { project
                        | shareAccessRules =
                            Dict.update shareUuid
                                (\_ ->
                                    Just
                                        (RDPP.RemoteDataPlusPlus
                                            (RDPP.DoHave accessRules sharedModel.clientCurrentTime)
                                            (RDPP.NotLoading Nothing)
                                        )
                                )
                                project.shareAccessRules
                    }

                newSharedModel =
                    GetterSetters.modelUpdateProject sharedModel newProject
            in
            ( newSharedModel, Cmd.none )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveShareExportLocations ( shareUuid, exportLocations ) ->
            let
                newProject =
                    { project
                        | shareExportLocations =
                            Dict.update shareUuid
                                (\_ ->
                                    Just
                                        (RDPP.RemoteDataPlusPlus
                                            (RDPP.DoHave exportLocations sharedModel.clientCurrentTime)
                                            (RDPP.NotLoading Nothing)
                                        )
                                )
                                project.shareExportLocations
                    }

                newSharedModel =
                    GetterSetters.modelUpdateProject sharedModel newProject
            in
            ( newSharedModel, Cmd.none )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveShares shares ->
            let
                newProject =
                    { project
                        | shares =
                            RDPP.RemoteDataPlusPlus
                                (RDPP.DoHave shares sharedModel.clientCurrentTime)
                                (RDPP.NotLoading Nothing)
                    }

                newSharedModel =
                    GetterSetters.modelUpdateProject sharedModel newProject
            in
            ( newSharedModel, Cmd.none )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveShareTypes shareTypes ->
            let
                newProject =
                    { project
                        | shareTypes =
                            RDPP.RemoteDataPlusPlus
                                (RDPP.DoHave shareTypes sharedModel.clientCurrentTime)
                                (RDPP.NotLoading Nothing)
                    }

                newSharedModel =
                    GetterSetters.modelUpdateProject sharedModel newProject
            in
            ( newSharedModel, Cmd.none )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        RequestCreateEc2Credential ->
            ( outerModel, Rest.Keystone.requestCreateEc2Credential project )
                |> mapToOuterMsg

        ReceiveEc2Credentials errorContext result ->
            -- OS-EC2 lists all user projects; cache only this project's tenant keys.
            case result of
                Ok creds ->
                    let
                        scopedCreds =
                            creds
                                |> List.filter (\cred -> cred.tenantId == project.auth.project.uuid)

                        newProject =
                            { project
                                | ec2Credentials =
                                    RDPP.RemoteDataPlusPlus
                                        (RDPP.DoHave scopedCreds sharedModel.clientCurrentTime)
                                        (RDPP.NotLoading Nothing)
                            }
                    in
                    ( GetterSetters.modelUpdateProject sharedModel newProject, Cmd.none )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        newProject =
                            { project
                                | ec2Credentials =
                                    RDPP.setNotLoading
                                        (Just ( httpError, sharedModel.clientCurrentTime ))
                                        project.ec2Credentials
                            }

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveCreateEc2Credential errorContext result ->
            case result of
                Ok _ ->
                    ApiModelHelpers.requestEc2Credentials (GetterSetters.projectIdentifier project) sharedModel
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        newProject =
                            { project
                                | ec2Credentials =
                                    RDPP.setNotLoading
                                        (Just ( httpError, sharedModel.clientCurrentTime ))
                                        project.ec2Credentials
                            }

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveContainers errorContext requestedMarker result ->
            -- First page replaces cached containers; marker pages append.
            case result of
                Ok page ->
                    let
                        accumulated =
                            OpenStack.ObjectStorage.stitchPage
                                requestedMarker
                                (RDPP.withDefault [] project.objectStorageContainers)
                                page

                        ( refreshStatus, cmd, modelForUpdate ) =
                            case ( OpenStack.ObjectStorage.markerForNextPage Rest.Swift.containerPageLimit page, project.endpoints.swift ) of
                                ( Just marker, Just url ) ->
                                    let
                                        nonce =
                                            sharedModel.swiftRequestNonce + 1

                                        modelWithNonce =
                                            { sharedModel | swiftRequestNonce = nonce }
                                    in
                                    ( RDPP.Loading
                                    , Rest.Swift.requestContainersPage project url sharedModel.clientCurrentTime nonce (Just marker)
                                    , modelWithNonce
                                    )

                                _ ->
                                    ( RDPP.NotLoading Nothing, Cmd.none, sharedModel )

                        newProject =
                            { project
                                | objectStorageContainers =
                                    RDPP.RemoteDataPlusPlus
                                        (RDPP.DoHave accumulated sharedModel.clientCurrentTime)
                                        refreshStatus
                            }

                        newSharedModel =
                            GetterSetters.modelUpdateProject modelForUpdate newProject
                    in
                    ( newSharedModel, cmd )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        newProject =
                            { project
                                | objectStorageContainers =
                                    RDPP.setNotLoading
                                        (Just ( httpError, sharedModel.clientCurrentTime ))
                                        project.objectStorageContainers
                            }

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        RequestCreateContainer containerName ->
            case project.endpoints.swift of
                Just swiftUrl ->
                    ( outerModel, Rest.Swift.requestCreateContainer project swiftUrl containerName )
                        |> mapToOuterMsg

                Nothing ->
                    ( outerModel, Cmd.none )

        RequestDeleteContainer containerName recursive ->
            case project.endpoints.swift of
                Just swiftUrl ->
                    if recursive then
                        let
                            nonce =
                                sharedModel.swiftRequestNonce + 1

                            newSharedModel =
                                { sharedModel | swiftRequestNonce = nonce }
                        in
                        ( { outerModel | sharedModel = newSharedModel }
                        , Rest.Swift.requestContainerObjectNames project swiftUrl sharedModel.clientCurrentTime nonce containerName Rest.Swift.recursiveDeleteMaxCycles
                        )
                            |> mapToOuterMsg

                    else
                        ( outerModel, Rest.Swift.requestDeleteContainer project swiftUrl containerName )
                            |> mapToOuterMsg

                Nothing ->
                    ( outerModel, Cmd.none )

        ReceiveCreateContainer errorContext result ->
            case result of
                Ok () ->
                    let
                        ( newOuterModel, refreshCmd ) =
                            ApiModelHelpers.requestObjectStorageContainers (GetterSetters.projectIdentifier project) sharedModel
                                |> mapToOuterMsg
                                |> mapToOuterModel outerModel
                    in
                    -- The create page has done its job, so send the user to the list that now
                    -- holds the new container, the way a created volume returns to its list.
                    ( newOuterModel
                    , Cmd.batch
                        [ refreshCmd
                        , Route.pushUrl sharedModel.viewContext
                            (Route.ProjectRoute (GetterSetters.projectIdentifier project) Route.ObjectStorageList)
                        ]
                    )

                Err httpError ->
                    processProjectSynchronousApiError sharedModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveDeleteContainer errorContext result ->
            case result of
                Ok () ->
                    ApiModelHelpers.requestObjectStorageContainers (GetterSetters.projectIdentifier project) sharedModel
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpError ->
                    processProjectSynchronousApiError sharedModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveContainerObjectNamesForDeletion errorContext containerName budget result ->
            case ( result, project.endpoints.swift ) of
                ( Ok names, Just swiftUrl ) ->
                    case names of
                        [] ->
                            ( outerModel, Rest.Swift.requestDeleteContainer project swiftUrl containerName )
                                |> mapToOuterMsg

                        _ :: _ ->
                            if budget <= 0 then
                                -- Bound the re-list loop so recursive delete cannot spin forever.
                                processProjectStringError sharedModel
                                    errorContext
                                    ("Gave up deleting " ++ Helpers.String.pluralize sharedModel.viewContext.localization.objectStoreObject ++ " in " ++ sharedModel.viewContext.localization.objectStoreContainer ++ " " ++ containerName ++ " after too many attempts; some " ++ Helpers.String.pluralize sharedModel.viewContext.localization.objectStoreObject ++ " may remain.")
                                    |> Helpers.pipelineCmd
                                        (ApiModelHelpers.requestObjectStorageContainers (GetterSetters.projectIdentifier project))
                                    |> mapToOuterMsg
                                    |> mapToOuterModel outerModel

                            else
                                case OpenStack.ObjectStorage.chunkForBulkDelete names of
                                    firstChunk :: remainingChunks ->
                                        ( outerModel, Rest.Swift.requestBulkDeleteContainerObjects project swiftUrl containerName budget remainingChunks firstChunk )
                                            |> mapToOuterMsg

                                    [] ->
                                        ( outerModel, Rest.Swift.requestDeleteContainer project swiftUrl containerName )
                                            |> mapToOuterMsg

                ( Ok _, Nothing ) ->
                    ( outerModel, Cmd.none )

                ( Err httpError, _ ) ->
                    processProjectSynchronousApiError sharedModel errorContext httpError
                        |> Helpers.pipelineCmd
                            (ApiModelHelpers.requestObjectStorageContainers (GetterSetters.projectIdentifier project))
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveBulkDeleteContainerObjects errorContext containerName budget remainingChunks result ->
            case ( result, project.endpoints.swift ) of
                ( Ok bulkResult, Just swiftUrl ) ->
                    if OpenStack.ObjectStorage.bulkDeleteSucceeded bulkResult then
                        case remainingChunks of
                            nextChunk :: restChunks ->
                                ( outerModel, Rest.Swift.requestBulkDeleteContainerObjects project swiftUrl containerName budget restChunks nextChunk )
                                    |> mapToOuterMsg

                            [] ->
                                let
                                    nonce =
                                        sharedModel.swiftRequestNonce + 1

                                    newSharedModel =
                                        { sharedModel | swiftRequestNonce = nonce }
                                in
                                ( { outerModel | sharedModel = newSharedModel }
                                , Rest.Swift.requestContainerObjectNames project swiftUrl sharedModel.clientCurrentTime nonce containerName (budget - 1)
                                )
                                    |> mapToOuterMsg

                    else
                        let
                            errorMessage =
                                if List.isEmpty bulkResult.errors then
                                    "Bulk delete reported " ++ bulkResult.responseStatus

                                else
                                    "Some "
                                        ++ Helpers.String.pluralize sharedModel.viewContext.localization.objectStoreObject
                                        ++ " could not be deleted: "
                                        ++ (bulkResult.errors
                                                |> List.map (\( path, status ) -> path ++ " (" ++ status ++ ")")
                                                |> String.join ", "
                                           )
                        in
                        processProjectStringError sharedModel errorContext errorMessage
                            |> Helpers.pipelineCmd
                                (ApiModelHelpers.requestObjectStorageContainers (GetterSetters.projectIdentifier project))
                            |> mapToOuterMsg
                            |> mapToOuterModel outerModel

                ( Ok _, Nothing ) ->
                    ( outerModel, Cmd.none )

                ( Err httpError, _ ) ->
                    processProjectSynchronousApiError sharedModel errorContext httpError
                        |> Helpers.pipelineCmd
                            (ApiModelHelpers.requestObjectStorageContainers (GetterSetters.projectIdentifier project))
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        RequestObjectListingPage containerName maybePrefix maybeMarker ->
            case project.endpoints.swift of
                Just swiftUrl ->
                    let
                        newProject =
                            GetterSetters.projectSetObjectStorageListingLoading containerName maybePrefix project

                        newSharedModel =
                            GetterSetters.modelUpdateProject sharedModel newProject

                        nonce =
                            newSharedModel.swiftRequestNonce + 1

                        newerSharedModel =
                            { newSharedModel | swiftRequestNonce = nonce }
                    in
                    ( newerSharedModel, Rest.Swift.requestObjects project swiftUrl sharedModel.clientCurrentTime nonce containerName maybePrefix maybeMarker )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Nothing ->
                    ( outerModel, Cmd.none )

        ReceiveObjectListing errorContext containerName maybePrefix requestedMarker result ->
            -- First page replaces cached objects; marker pages append.
            case result of
                Ok page ->
                    let
                        visiblePage =
                            OpenStack.ObjectStorage.hidePrefixPlaceholder maybePrefix page

                        existing =
                            GetterSetters.projectLookupObjectStorageListing containerName maybePrefix project
                                |> RDPP.withDefault { objects = [], subdirs = [], nextMarker = Nothing }

                        accumulatedRows =
                            { objects = OpenStack.ObjectStorage.stitchPage requestedMarker existing.objects visiblePage.objects
                            , subdirs = OpenStack.ObjectStorage.stitchPage requestedMarker existing.subdirs visiblePage.subdirs
                            , nextMarker = Nothing
                            }

                        accumulated =
                            { accumulatedRows
                                | nextMarker =
                                    OpenStack.ObjectStorage.nextListingMarker
                                        OpenStack.ObjectStorage.listingPageLimit
                                        page
                                        accumulatedRows
                            }

                        newListing =
                            RDPP.RemoteDataPlusPlus
                                (RDPP.DoHave accumulated sharedModel.clientCurrentTime)
                                (RDPP.NotLoading Nothing)

                        newProject =
                            GetterSetters.projectSetObjectStorageListing containerName maybePrefix newListing project

                        newSharedModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    ( newSharedModel, Cmd.none )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        newListing =
                            RDPP.setNotLoading
                                (Just ( httpError, sharedModel.clientCurrentTime ))
                                (GetterSetters.projectLookupObjectStorageListing containerName maybePrefix project)

                        newProject =
                            GetterSetters.projectSetObjectStorageListing containerName maybePrefix newListing project

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        RequestDeleteObject containerName maybePrefix objectName ->
            case project.endpoints.swift of
                Just swiftUrl ->
                    ( outerModel, Rest.Swift.requestDeleteObject project swiftUrl containerName maybePrefix objectName )
                        |> mapToOuterMsg

                Nothing ->
                    ( outerModel, Cmd.none )

        ReceiveDeleteObject errorContext containerName maybePrefix result ->
            case result of
                Ok () ->
                    ApiModelHelpers.requestObjectStorageObjects (GetterSetters.projectIdentifier project) containerName maybePrefix sharedModel
                        |> Helpers.pipelineCmd
                            (ApiModelHelpers.requestObjectStorageContainers (GetterSetters.projectIdentifier project))
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpError ->
                    processProjectSynchronousApiError sharedModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        RequestBulkDeleteObjects containerName maybePrefix objectNames ->
            case project.endpoints.swift of
                Just swiftUrl ->
                    -- Chunk bulk-delete requests to stay within Swift's per-request cap.
                    ( outerModel
                    , objectNames
                        |> OpenStack.ObjectStorage.chunkForBulkDelete
                        |> List.map (Rest.Swift.requestBulkDelete project swiftUrl containerName maybePrefix)
                        |> Cmd.batch
                    )
                        |> mapToOuterMsg

                Nothing ->
                    ( outerModel, Cmd.none )

        ReceiveBulkDeleteObjects errorContext containerName maybePrefix result ->
            -- Swift can return 200 on partial failure, so trust the parsed body.
            let
                refresh model_ =
                    ApiModelHelpers.requestObjectStorageObjects (GetterSetters.projectIdentifier project) containerName maybePrefix model_
                        |> Helpers.pipelineCmd
                            (ApiModelHelpers.requestObjectStorageContainers (GetterSetters.projectIdentifier project))
            in
            case result of
                Ok bulkResult ->
                    if OpenStack.ObjectStorage.bulkDeleteSucceeded bulkResult then
                        refresh sharedModel
                            |> mapToOuterMsg
                            |> mapToOuterModel outerModel

                    else
                        let
                            ( refreshedModel, refreshCmd ) =
                                refresh sharedModel

                            errorMessage =
                                if List.isEmpty bulkResult.errors then
                                    "Bulk delete reported " ++ bulkResult.responseStatus

                                else
                                    "Some "
                                        ++ Helpers.String.pluralize sharedModel.viewContext.localization.objectStoreObject
                                        ++ " could not be deleted: "
                                        ++ (bulkResult.errors
                                                |> List.map (\( path, status ) -> path ++ " (" ++ status ++ ")")
                                                |> String.join ", "
                                           )

                            ( erroredModel, errorCmd ) =
                                processProjectStringError refreshedModel errorContext errorMessage
                        in
                        ( erroredModel, Cmd.batch [ refreshCmd, errorCmd ] )
                            |> mapToOuterMsg
                            |> mapToOuterModel outerModel

                Err httpError ->
                    processProjectSynchronousApiError sharedModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        RequestUploadObjects containerName maybePrefix files ->
            -- Reject oversized files before reading them into memory.
            case project.endpoints.swift of
                Just _ ->
                    let
                        prefixStr =
                            Maybe.withDefault "" maybePrefix

                        processFile file ( accProject, accCmds ) =
                            let
                                objectName =
                                    prefixStr ++ File.name file

                                sizeBytes =
                                    File.size file

                                -- Unique ids guard against stale completions after re-enqueue.
                                uploadId =
                                    OpenStack.ObjectStorage.nextUploadId accProject.objectStorageUploads
                            in
                            case OpenStack.ObjectStorage.uploadSizeError sizeBytes of
                                Just reason ->
                                    ( GetterSetters.projectEnqueueUpload
                                        { id = uploadId
                                        , containerName = containerName
                                        , prefix = maybePrefix
                                        , objectName = objectName
                                        , sizeBytes = sizeBytes
                                        , status = OpenStack.ObjectStorage.Rejected reason
                                        }
                                        accProject
                                    , accCmds
                                    )

                                Nothing ->
                                    let
                                        readCmd =
                                            Task.perform
                                                (\bytes ->
                                                    let
                                                        contentType =
                                                            if File.mime file == "" then
                                                                OpenStack.ObjectStorage.contentTypeForFilename (File.name file)

                                                            else
                                                                File.mime file
                                                    in
                                                    ProjectMsg (GetterSetters.projectIdentifier project)
                                                        (ReceiveUploadObjectBytes uploadId containerName maybePrefix objectName contentType bytes)
                                                )
                                                (File.toBytes file)
                                    in
                                    ( GetterSetters.projectEnqueueUpload
                                        { id = uploadId
                                        , containerName = containerName
                                        , prefix = maybePrefix
                                        , objectName = objectName
                                        , sizeBytes = sizeBytes
                                        , status = OpenStack.ObjectStorage.Queued
                                        }
                                        accProject
                                    , readCmd :: accCmds
                                    )

                        ( updatedProject, cmds ) =
                            List.foldl processFile ( project, [] ) files
                    in
                    ( GetterSetters.modelUpdateProject sharedModel updatedProject, Cmd.batch cmds )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Nothing ->
                    ( outerModel, Cmd.none )

        ReceiveUploadObjectBytes uploadId containerName maybePrefix objectName contentType bytes ->
            -- The id-guard prevents stale file-read completions from reviving old rows.
            case project.endpoints.swift of
                Just swiftUrl ->
                    let
                        newProject =
                            GetterSetters.projectSetUploadStatusById uploadId OpenStack.ObjectStorage.Uploading project
                    in
                    ( GetterSetters.modelUpdateProject sharedModel newProject
                    , Rest.Swift.requestUploadObject project swiftUrl containerName maybePrefix objectName uploadId contentType bytes
                    )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Nothing ->
                    ( outerModel, Cmd.none )

        ReceiveUploadObject errorContext uploadId containerName maybePrefix result ->
            case result of
                Ok () ->
                    let
                        newModel =
                            GetterSetters.projectSetUploadStatusById uploadId OpenStack.ObjectStorage.Succeeded project
                                |> GetterSetters.modelUpdateProject sharedModel
                    in
                    ApiModelHelpers.requestObjectStorageObjects (GetterSetters.projectIdentifier project) containerName maybePrefix newModel
                        |> Helpers.pipelineCmd
                            (ApiModelHelpers.requestObjectStorageContainers (GetterSetters.projectIdentifier project))
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        newModel =
                            GetterSetters.projectSetUploadStatusById uploadId (OpenStack.ObjectStorage.Failed (Helpers.httpErrorWithBodyToString httpError)) project
                                |> GetterSetters.modelUpdateProject sharedModel
                    in
                    processProjectSynchronousApiError newModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ClearFinishedUploads ->
            ( GetterSetters.projectClearFinishedUploads project
                |> GetterSetters.modelUpdateProject sharedModel
            , Cmd.none
            )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        RequestDownloadObject containerName objectName ->
            case project.endpoints.swift of
                Just swiftUrl ->
                    let
                        nonce =
                            sharedModel.swiftRequestNonce + 1

                        newSharedModel =
                            { sharedModel | swiftRequestNonce = nonce }
                    in
                    ( { outerModel | sharedModel = newSharedModel }
                    , Rest.Swift.requestDownloadObject project swiftUrl sharedModel.clientCurrentTime nonce containerName objectName
                    )
                        |> mapToOuterMsg

                Nothing ->
                    ( outerModel, Cmd.none )

        ReceiveDownloadObject errorContext objectName result ->
            case result of
                Ok bytes ->
                    let
                        basename =
                            objectName |> String.split "/" |> List.reverse |> List.head |> Maybe.withDefault objectName
                    in
                    ( outerModel, File.Download.bytes basename (OpenStack.ObjectStorage.contentTypeForFilename basename) bytes )

                Err httpError ->
                    processProjectSynchronousApiError sharedModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        RequestCopyObject sourceContainer sourcePrefix sourceObject destContainer destObject isMove ->
            case project.endpoints.swift of
                Just swiftUrl ->
                    ( outerModel, Rest.Swift.requestCopyObject project swiftUrl sourceContainer sourcePrefix sourceObject destContainer destObject isMove )
                        |> mapToOuterMsg

                Nothing ->
                    ( outerModel, Cmd.none )

        ReceiveCopyObject errorContext sourceContainer sourcePrefix sourceObject destContainer destObject isMove result ->
            -- For move, delete the source only after the copy returns 2xx.
            case result of
                Ok () ->
                    let
                        destPrefix =
                            OpenStack.ObjectStorage.objectContainingPrefix destObject

                        ( refreshedModel, refreshCmd ) =
                            ApiModelHelpers.requestObjectStorageObjects (GetterSetters.projectIdentifier project) destContainer destPrefix sharedModel
                                |> Helpers.pipelineCmd
                                    (ApiModelHelpers.requestObjectStorageContainers (GetterSetters.projectIdentifier project))

                        moveCmd =
                            case ( isMove, project.endpoints.swift ) of
                                ( True, Just swiftUrl ) ->
                                    Rest.Swift.requestDeleteObject project swiftUrl sourceContainer sourcePrefix sourceObject

                                _ ->
                                    Cmd.none
                    in
                    ( refreshedModel, Cmd.batch [ refreshCmd, moveCmd ] )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpError ->
                    processProjectSynchronousApiError sharedModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        RequestCreateFolder containerName maybePrefix placeholderName ->
            case project.endpoints.swift of
                Just swiftUrl ->
                    ( outerModel, Rest.Swift.requestCreateFolder project swiftUrl containerName maybePrefix placeholderName )
                        |> mapToOuterMsg

                Nothing ->
                    ( outerModel, Cmd.none )

        ReceiveCreateFolder errorContext containerName maybePrefix result ->
            case result of
                Ok () ->
                    ApiModelHelpers.requestObjectStorageObjects (GetterSetters.projectIdentifier project) containerName maybePrefix sharedModel
                        |> Helpers.pipelineCmd
                            (ApiModelHelpers.requestObjectStorageContainers (GetterSetters.projectIdentifier project))
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpError ->
                    processProjectSynchronousApiError sharedModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveContainerMetadata errorContext containerName result ->
            case result of
                Ok metadata ->
                    let
                        newMetadata =
                            RDPP.RemoteDataPlusPlus
                                (RDPP.DoHave metadata sharedModel.clientCurrentTime)
                                (RDPP.NotLoading Nothing)

                        newProject =
                            GetterSetters.projectSetObjectStorageContainerMetadata containerName newMetadata project

                        newSharedModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    ( newSharedModel, Cmd.none )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        newMetadata =
                            RDPP.setNotLoading
                                (Just ( httpError, sharedModel.clientCurrentTime ))
                                (GetterSetters.projectLookupObjectStorageContainerMetadata containerName project)

                        newProject =
                            GetterSetters.projectSetObjectStorageContainerMetadata containerName newMetadata project

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        RequestSetContainerAcl containerName aclUpdate ->
            case project.endpoints.swift of
                Just swiftUrl ->
                    ( outerModel, Rest.Swift.postContainerMetadata project swiftUrl containerName aclUpdate )
                        |> mapToOuterMsg

                Nothing ->
                    ( outerModel, Cmd.none )

        ReceiveSetContainerMetadata errorContext containerName result ->
            case result of
                Ok () ->
                    ApiModelHelpers.requestObjectStorageContainerMetadata (GetterSetters.projectIdentifier project) containerName sharedModel
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpError ->
                    processProjectSynchronousApiError sharedModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveDeleteShare shareUuid ->
            ( outerModel
            , case outerModel.viewState of
                ProjectView _ (ShareDetail pageModel) ->
                    -- If we are on the share detail page, navigate to the shares list.
                    if pageModel.shareUuid == shareUuid then
                        Route.pushUrl sharedModel.viewContext (Route.ProjectRoute (GetterSetters.projectIdentifier project) Route.ShareList)

                    else
                        Cmd.none

                _ ->
                    Cmd.none
            )

        ReceiveCreateVolume ->
            {- Should we add new volume to model now? -}
            ( outerModel
            , Route.pushUrl sharedModel.viewContext (Route.ProjectRoute (GetterSetters.projectIdentifier project) Route.VolumeList)
            )

        ReceiveVolumes errorContext result ->
            case result of
                Ok volumes ->
                    let
                        -- Look for any server backing volumes that were created with no name, and give them a reasonable name
                        updateVolNameCmds : List (Cmd SharedMsg)
                        updateVolNameCmds =
                            RDPP.withDefault [] project.servers
                                -- List of tuples containing server and Maybe boot vol
                                |> List.map
                                    (\s ->
                                        ( s
                                        , GetterSetters.getBootVolume project s.osProps.uuid
                                        )
                                    )
                                -- We only care about servers created by exosphere
                                |> List.filter
                                    (\t ->
                                        case Tuple.first t |> .exoProps |> .serverOrigin of
                                            ServerFromExo _ ->
                                                True

                                            ServerNotFromExo ->
                                                False
                                    )
                                -- We only care about servers created as current OpenStack user
                                |> List.filter
                                    (\t ->
                                        (Tuple.first t).osProps.details.userUuid
                                            == project.auth.user.uuid
                                    )
                                -- We only care about servers with a non-empty name
                                |> List.filter
                                    (\t ->
                                        Tuple.first t
                                            |> .osProps
                                            |> .name
                                            |> String.isEmpty
                                            |> not
                                    )
                                -- We only care about volume-backed servers
                                |> List.filterMap
                                    (\t ->
                                        case t of
                                            ( server, Just vol ) ->
                                                -- Flatten second part of tuple
                                                Just ( server, vol )

                                            _ ->
                                                Nothing
                                    )
                                -- We only care about unnamed backing volumes
                                |> List.filter
                                    (\t ->
                                        Tuple.second t
                                            |> .name
                                            |> Maybe.withDefault ""
                                            |> String.isEmpty
                                    )
                                |> List.map
                                    (\t ->
                                        OSVolumes.requestUpdateVolumeName
                                            project
                                            (t |> Tuple.second |> .uuid)
                                            ("boot-vol-"
                                                ++ (t |> Tuple.first |> .osProps |> .name)
                                            )
                                    )

                        newProject =
                            { project
                                | volumes =
                                    RDPP.RemoteDataPlusPlus
                                        (RDPP.DoHave volumes sharedModel.clientCurrentTime)
                                        (RDPP.NotLoading Nothing)
                            }

                        newSharedModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    ( newSharedModel, Cmd.batch updateVolNameCmds )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        newProject =
                            { project
                                | volumes =
                                    RDPP.setNotLoading
                                        (Just ( httpError, sharedModel.clientCurrentTime ))
                                        project.volumes
                            }

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveVolumeSnapshots snapshots ->
            let
                newProject =
                    { project
                        | volumeSnapshots =
                            RDPP.RemoteDataPlusPlus
                                (RDPP.DoHave snapshots sharedModel.clientCurrentTime)
                                (RDPP.NotLoading Nothing)
                    }

                newSharedModel =
                    GetterSetters.modelUpdateProject sharedModel newProject
            in
            ( newSharedModel, Cmd.none )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveDeleteVolume ->
            ( outerModel, OSVolumes.requestVolumes project )
                |> mapToOuterMsg

        ReceiveDeleteVolumeSnapshot ->
            ApiModelHelpers.requestVolumeSnapshots (GetterSetters.projectIdentifier project) sharedModel
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveUpdateVolumeName ->
            ( outerModel, OSVolumes.requestVolumes project )
                |> mapToOuterMsg

        ReceiveAttachVolume errorContext ( serverUuid, volumeUuid ) result ->
            case result of
                Ok attachment ->
                    let
                        newProject =
                            GetterSetters.projectUpsertServerVolumeAction project
                                attachment.serverUuid
                                { action = ServerVolumeActions.AttachVolume attachment.volumeUuid
                                , status = ServerVolumeActions.Accepted
                                }
                    in
                    ( GetterSetters.modelUpdateProject sharedModel newProject
                    , Route.pushUrl sharedModel.viewContext (Route.ProjectRoute (GetterSetters.projectIdentifier project) <| Route.VolumeMountInstructions attachment)
                    )
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        -- Remove the failed pending action.
                        newProject =
                            GetterSetters.projectDeleteServerVolumeAction project
                                serverUuid
                                { action = ServerVolumeActions.AttachVolume volumeUuid
                                , status = ServerVolumeActions.Pending
                                }

                        updatedSharedModel =
                            GetterSetters.modelUpdateProject sharedModel newProject

                        ( newSharedModel, errCmd ) =
                            processProjectSynchronousApiError updatedSharedModel errorContext httpError
                    in
                    ( newSharedModel, errCmd )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveDetachVolume errorContext ( serverUuid, volumeUuid ) result ->
            case result of
                Ok () ->
                    let
                        newProject =
                            GetterSetters.projectUpsertServerVolumeAction project
                                serverUuid
                                { action = ServerVolumeActions.DetachVolume volumeUuid
                                , status = ServerVolumeActions.Accepted
                                }
                    in
                    ( GetterSetters.modelUpdateProject sharedModel newProject
                    , OSVolumes.requestVolumes project
                    )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        -- Remove the failed pending action.
                        newProject =
                            GetterSetters.projectDeleteServerVolumeAction project
                                serverUuid
                                { action = ServerVolumeActions.DetachVolume volumeUuid
                                , status = ServerVolumeActions.Pending
                                }

                        updatedSharedModel =
                            GetterSetters.modelUpdateProject sharedModel newProject

                        ( newSharedModel, errCmd ) =
                            processProjectSynchronousApiError updatedSharedModel errorContext httpError
                    in
                    ( newSharedModel, errCmd )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveAppCredential appCredential ->
            let
                newProject =
                    { project | secret = ApplicationCredential appCredential }
            in
            ( GetterSetters.modelUpdateProject sharedModel newProject, Cmd.none )
                |> mapToOuterModel outerModel

        ReceiveComputeQuota errorContext result ->
            case result of
                Ok quota ->
                    let
                        newProject =
                            { project
                                | computeQuota =
                                    RDPP.RemoteDataPlusPlus
                                        (RDPP.DoHave quota sharedModel.clientCurrentTime)
                                        (RDPP.NotLoading Nothing)
                            }
                    in
                    ( GetterSetters.modelUpdateProject sharedModel newProject, Cmd.none )
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        newProject =
                            { project | computeQuota = RDPP.setNotLoading (Just ( httpError, sharedModel.clientCurrentTime )) project.computeQuota }

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveRegisteredLimits errorContext result ->
            case result of
                Ok registeredLimits ->
                    let
                        newProject =
                            { project
                                | registeredLimits =
                                    RDPP.RemoteDataPlusPlus
                                        (RDPP.DoHave registeredLimits sharedModel.clientCurrentTime)
                                        (RDPP.NotLoading Nothing)
                            }
                    in
                    ( GetterSetters.modelUpdateProject sharedModel newProject, Cmd.none )
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        newProject =
                            { project | registeredLimits = RDPP.setNotLoading (Just ( httpError, sharedModel.clientCurrentTime )) project.registeredLimits }

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveProjectLimits errorContext result ->
            case result of
                Ok projectLimits ->
                    let
                        newProject =
                            { project
                                | projectLimits =
                                    RDPP.RemoteDataPlusPlus
                                        (RDPP.DoHave projectLimits sharedModel.clientCurrentTime)
                                        (RDPP.NotLoading Nothing)
                            }
                    in
                    ( GetterSetters.modelUpdateProject sharedModel newProject, Cmd.none )
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        newProject =
                            { project | projectLimits = RDPP.setNotLoading (Just ( httpError, sharedModel.clientCurrentTime )) project.projectLimits }

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveProjectUsages errorContext result ->
            case result of
                Ok usages ->
                    let
                        newProject =
                            { project
                                | projectUsages =
                                    RDPP.RemoteDataPlusPlus
                                        (RDPP.DoHave usages sharedModel.clientCurrentTime)
                                        (RDPP.NotLoading Nothing)
                            }
                    in
                    ( GetterSetters.modelUpdateProject sharedModel newProject, Cmd.none )
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        newProject =
                            { project | projectUsages = RDPP.setNotLoading (Just ( httpError, sharedModel.clientCurrentTime )) project.projectUsages }

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject

                        newErrorContext =
                            -- Some clouds' policy forbids reading placement usages. The data is optional and polled, so a 403 is logged rather than shown.
                            if httpError.error == Http.BadStatus 403 then
                                { errorContext | level = ErrorDebug }

                            else
                                errorContext
                    in
                    processProjectSynchronousApiError newModel newErrorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveVolumeQuota errorContext result ->
            case result of
                Ok quota ->
                    let
                        newProject =
                            { project
                                | volumeQuota =
                                    RDPP.RemoteDataPlusPlus
                                        (RDPP.DoHave quota sharedModel.clientCurrentTime)
                                        (RDPP.NotLoading Nothing)
                            }
                    in
                    ( GetterSetters.modelUpdateProject sharedModel newProject, Cmd.none )
                        |> mapToOuterModel outerModel
                        |> pipelineCmdOuterModelMsg (updateUnderlying (ServerCreateMsg Page.ServerCreate.GotFlavorsImagesOrVolumeQuota))

                Err httpError ->
                    let
                        newProject =
                            { project | volumeQuota = RDPP.setNotLoading (Just ( httpError, sharedModel.clientCurrentTime )) project.volumeQuota }

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveNetworkQuota errorContext result ->
            case result of
                Ok quota ->
                    let
                        newProject =
                            { project
                                | networkQuota =
                                    RDPP.RemoteDataPlusPlus
                                        (RDPP.DoHave quota sharedModel.clientCurrentTime)
                                        (RDPP.NotLoading Nothing)
                            }
                    in
                    ( GetterSetters.modelUpdateProject sharedModel newProject, Cmd.none )
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        newProject =
                            { project | networkQuota = RDPP.setNotLoading (Just ( httpError, sharedModel.clientCurrentTime )) project.networkQuota }

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveShareQuota errorContext result ->
            case result of
                Ok quota ->
                    let
                        newProject =
                            { project | shareQuota = RDPP.RemoteDataPlusPlus (RDPP.DoHave quota sharedModel.clientCurrentTime) (RDPP.NotLoading Nothing) }
                    in
                    ( GetterSetters.modelUpdateProject sharedModel newProject, Cmd.none )
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        newProject =
                            { project | shareQuota = RDPP.setNotLoading (Just ( httpError, sharedModel.clientCurrentTime )) project.shareQuota }

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    processProjectSynchronousApiError newModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        RequestDeleteImage imageUuid ->
            ( outerModel, Rest.Glance.requestDeleteImage project imageUuid )
                |> mapToOuterMsg

        ReceiveDeleteImage imageUuid ->
            Rest.Glance.receiveDeleteImage sharedModel project imageUuid
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveJetstream2Allocations result ->
            case result of
                Ok allocation ->
                    let
                        newProject =
                            { project
                                | jetstream2Allocations =
                                    RDPP.RemoteDataPlusPlus
                                        (RDPP.DoHave allocation sharedModel.clientCurrentTime)
                                        (RDPP.NotLoading Nothing)
                            }
                    in
                    ( GetterSetters.modelUpdateProject sharedModel newProject, Cmd.none )
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        oldAllocationData =
                            project.jetstream2Allocations.data

                        newProject =
                            { project
                                | jetstream2Allocations =
                                    RDPP.RemoteDataPlusPlus oldAllocationData
                                        (RDPP.NotLoading (Just ( httpError, sharedModel.clientCurrentTime )))
                            }

                        newModel =
                            GetterSetters.modelUpdateProject sharedModel newProject

                        errorContext =
                            ErrorContext
                                "Receive Jetstream2 allocation information"
                                ErrorCrit
                                (Just "Please open a ticket with Jetstream2 support.")
                    in
                    processProjectSynchronousApiError newModel errorContext httpError
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveServerImage maybeImage ->
            case maybeImage of
                Nothing ->
                    ( outerModel, Cmd.none )

                Just image ->
                    let
                        newProject =
                            { project | serverImages = image :: project.serverImages }
                    in
                    ( GetterSetters.modelUpdateProject sharedModel newProject, Cmd.none )
                        |> mapToOuterModel outerModel


processServerSpecificMsg : OuterModel -> Project -> Server -> ServerSpecificMsgConstructor -> ( OuterModel, Cmd OuterMsg )
processServerSpecificMsg outerModel project server serverMsgConstructor =
    let
        sharedModel =
            outerModel.sharedModel

        processProjectStringError : SharedModel -> ErrorContext -> String -> ( SharedModel, Cmd SharedMsg )
        processProjectStringError model errorContext error =
            State.Error.processProjectStringError model project errorContext error

        processProjectSynchronousApiError : SharedModel -> ErrorContext -> HttpErrorWithBody -> ( SharedModel, Cmd SharedMsg )
        processProjectSynchronousApiError model errorContext error =
            State.Error.processProjectSynchronousApiError model project errorContext error
    in
    case serverMsgConstructor of
        RequestDeleteServer retainFloatingIps ->
            let
                ( newProject, cmd ) =
                    requestDeleteServer project server.osProps.uuid retainFloatingIps
            in
            ( GetterSetters.modelUpdateProject sharedModel newProject, cmd )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        RequestShelveServer deleteFloatingIps ->
            let
                ( newProject, cmd ) =
                    requestShelveServer project server { deleteFloatingIps = deleteFloatingIps }
            in
            ( GetterSetters.modelUpdateProject sharedModel newProject, cmd )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        RequestAttachVolume volumeUuid ->
            let
                volumeName =
                    GetterSetters.volumeLookup project volumeUuid
                        |> Maybe.andThen .name

                volumeMetadata =
                    { key = OSTypes.volumeExoTags.serverMetadata ++ volumeUuid
                    , value =
                        Json.Encode.encode 0 <|
                            Json.Encode.object
                                [ ( "name"
                                  , volumeName
                                        |> Maybe.map Json.Encode.string
                                        |> Maybe.withDefault Json.Encode.null
                                  )
                                ]
                    }

                newProject =
                    GetterSetters.projectUpsertServerVolumeAction project
                        server.osProps.uuid
                        { action = ServerVolumeActions.AttachVolume volumeUuid
                        , status = ServerVolumeActions.Pending
                        }
            in
            ( GetterSetters.modelUpdateProject sharedModel newProject
            , Cmd.batch
                [ OSSvrVols.requestAttachVolume newProject server.osProps.uuid volumeUuid volumeMetadata.value
                , if GetterSetters.serverExoServerVersion server == Just 5 then
                    -- On this version, we need server metadata for `NamedMountpoints`.
                    Rest.Nova.requestSetServerMetadata newProject server.osProps.uuid volumeMetadata

                  else
                    Cmd.none
                ]
            )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        RequestCreateServerImage imageName ->
            let
                newRoute =
                    Route.ProjectRoute
                        (GetterSetters.projectIdentifier project)
                        Route.ProjectOverview

                createImageCmd =
                    Rest.Nova.requestCreateServerImage project server.osProps.uuid imageName
            in
            ( outerModel
            , Cmd.batch
                [ Cmd.map SharedMsg createImageCmd
                , Route.pushUrl sharedModel.viewContext newRoute
                ]
            )

        RequestServerSecurityGroupUpdates serverSecurityGroupUpdates ->
            let
                ( newProject, newCmd ) =
                    marshalServerActionRequestQueue
                        project
                        server.osProps.uuid
                        serverSecurityGroupUpdates

                newSharedModel =
                    GetterSetters.modelUpdateProject sharedModel newProject
            in
            ( { outerModel | sharedModel = newSharedModel }
            , newCmd
            )
                |> mapToOuterMsg

        RequestResizeServer flavorId ->
            let
                newProject =
                    GetterSetters.projectUpdateServerExoActions project
                        server.osProps.uuid
                        (\exoActions ->
                            { exoActions
                                | targetOpenstackStatus = Server.resizeTargetOpenstackStatus
                                , quotaRefreshTargetOpenstackStatus = Server.resizeQuotaRefreshTargetOpenstackStatus
                                , request = RDPP.setLoading exoActions.request
                                , unreachedTarget = Nothing
                            }
                        )

                newSharedModel =
                    GetterSetters.modelUpdateProject sharedModel newProject
            in
            ( { outerModel | sharedModel = newSharedModel }
            , Rest.Nova.requestServerResize project server.osProps.uuid flavorId
            )
                |> mapToOuterMsg

        RequestCreateServerFloatingIp maybeIp ->
            let
                toError errMsg =
                    processProjectStringError
                        sharedModel
                        (ErrorContext
                            ("create " ++ Helpers.String.indefiniteArticle sharedModel.viewContext.localization.floatingIpAddress ++ " " ++ sharedModel.viewContext.localization.floatingIpAddress)
                            ErrorCrit
                            Nothing
                        )
                        errMsg
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel
            in
            case ( GetterSetters.getExternalNetwork project, GetterSetters.getServerPorts project server.osProps.uuid ) of
                ( Nothing, _ ) ->
                    toError
                        ("Could not determine external network for "
                            ++ sharedModel.viewContext.localization.floatingIpAddress
                        )

                ( _, [] ) ->
                    toError
                        ("Could not determine network port for "
                            ++ sharedModel.viewContext.localization.virtualComputer
                        )

                ( Just net, firstPort :: _ ) ->
                    ( outerModel, Rest.Neutron.requestCreateFloatingIp project net (Just ( firstPort, server.osProps.uuid )) maybeIp False )
                        |> mapToOuterMsg

        RequestSetServerName newServerName ->
            let
                recordSetWithNameExists name =
                    project.dnsRecordSets
                        |> RDPP.withDefault []
                        |> List.any (\r -> r.name == name)

                oldHostname =
                    Helpers.sanitizeHostname server.osProps.name

                newHostname =
                    Helpers.sanitizeHostname newServerName

                oldDnsRecordSets : List OpenStack.DnsRecordSet.DnsRecordSet
                oldDnsRecordSets =
                    if oldHostname == newHostname then
                        -- when the hostname would not change, don't recreate any records
                        []

                    else
                        -- map2 is used so we don't accidentally delete a record without creating a replacement
                        Maybe.map2
                            (\hostname _ ->
                                GetterSetters.getServerDnsRecordSets project server.osProps.uuid
                                    -- Only match when a record fits the "expected" name for the old server name
                                    |> List.filter (\{ name, zone_name } -> (hostname ++ "." ++ zone_name) == name)
                            )
                            oldHostname
                            newHostname
                            |> Maybe.withDefault []

                newDnsRecordSetRequests : List Rest.Designate.DnsRecordSetRequest
                newDnsRecordSetRequests =
                    newHostname
                        |> Maybe.map
                            (\hostname ->
                                oldDnsRecordSets
                                    |> List.map
                                        (\oldRecord ->
                                            { zone_id = oldRecord.zone_id
                                            , name = hostname ++ "." ++ oldRecord.zone_name
                                            , type_ = oldRecord.type_
                                            , records = oldRecord.records
                                            , description =
                                                String.join " "
                                                    [ "Created for"
                                                    , sharedModel.viewContext.localization.virtualComputer
                                                    , newServerName
                                                    ]
                                            , ttl = oldRecord.ttl
                                            }
                                        )
                            )
                        |> Maybe.withDefault []
                        |> List.filter (\req -> not (recordSetWithNameExists req.name))
            in
            ( outerModel
            , Cmd.batch
                [ Rest.Nova.requestSetServerName project server.osProps.uuid newServerName
                , Rest.Nova.requestSetServerHostName project server.osProps.uuid newServerName
                , oldDnsRecordSets
                    |> List.map (Rest.Designate.requestDeleteRecordSet ErrorCrit project)
                    |> Cmd.batch
                , newDnsRecordSetRequests
                    |> List.map (Rest.Designate.requestCreateRecordSet ErrorCrit project)
                    |> Cmd.batch
                ]
            )
                |> mapToOuterMsg

        RequestCreateServerHostname ( zone, ipAddress ) ->
            let
                hostname_ =
                    Helpers.sanitizeHostname server.osProps.name
            in
            case hostname_ of
                Just hostname ->
                    ( outerModel
                    , Rest.Designate.requestCreateRecordSet ErrorCrit
                        project
                        { zone_id = zone.zone_id
                        , name = hostname ++ "." ++ zone.zone_name
                        , type_ = OpenStack.DnsRecordSet.ARecord
                        , records = Set.singleton ipAddress
                        , description =
                            String.join " "
                                [ "Created for"
                                , sharedModel.viewContext.localization.virtualComputer
                                , server.osProps.name
                                ]
                        , ttl = Nothing
                        }
                    )
                        |> mapToOuterMsg

                Nothing ->
                    let
                        errMsg =
                            "Could not determine a valid "
                                ++ sharedModel.viewContext.localization.hostname
                                ++ " for "
                                ++ sharedModel.viewContext.localization.virtualComputer
                                ++ " named '"
                                ++ server.osProps.name
                                ++ "'."

                        errorContext =
                            ErrorContext
                                ("create DNS record in zone " ++ zone.zone_name)
                                ErrorCrit
                                Nothing
                    in
                    processProjectStringError sharedModel errorContext errMsg
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ReceiveServerAction errorContext result ->
            case result of
                Ok () ->
                    let
                        -- Set the ServerExoAction result.
                        updatedProject =
                            GetterSetters.projectUpdateServerExoActions project
                                server.osProps.uuid
                                (\exoActions ->
                                    { exoActions
                                        | request =
                                            RDPP.RemoteDataPlusPlus
                                                (RDPP.DoHave () sharedModel.clientCurrentTime)
                                                (RDPP.NotLoading Nothing)
                                    }
                                )

                        updatedSharedModel =
                            GetterSetters.modelUpdateProject sharedModel updatedProject

                        -- Refresh the affected server's details.
                        ( newSharedModel, cmd ) =
                            ApiModelHelpers.requestServer (GetterSetters.projectIdentifier project) NoInteraction server.osProps.uuid updatedSharedModel
                                |> Helpers.pipelineCmd (ApiModelHelpers.requestServerEvents (GetterSetters.projectIdentifier project) server.osProps.uuid)
                    in
                    ( newSharedModel, cmd )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpError ->
                    let
                        updatedProject =
                            GetterSetters.projectUpdateServerExoActions project
                                server.osProps.uuid
                                (Server.failAction httpError sharedModel.clientCurrentTime server.osProps.details.openstackStatus)

                        updatedSharedModel =
                            GetterSetters.modelUpdateProject sharedModel updatedProject

                        ( newSharedModel, errCmd ) =
                            processProjectSynchronousApiError updatedSharedModel
                                (hintIfAwaitingConfirmation
                                    (GetterSetters.getServerExoActions updatedProject server.osProps.uuid)
                                    errorContext
                                )
                                httpError
                    in
                    ( newSharedModel, errCmd )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        ResetServerAction ->
            let
                exoActions =
                    GetterSetters.getServerExoActions project server.osProps.uuid

                -- Stop showing an unconfirmed delete as deleting; if it did take effect, the server leaves the list.
                projectWithServer =
                    if Server.isAwaitingDeleteConfirmation exoActions then
                        let
                            oldExoProps =
                                server.exoProps
                        in
                        GetterSetters.projectUpdateServer project
                            { server | exoProps = { oldExoProps | deletionAttempted = False } }

                    else
                        project

                updatedProject =
                    GetterSetters.projectDeleteServerExoAction projectWithServer server.osProps.uuid

                updatedSharedModel =
                    GetterSetters.modelUpdateProject sharedModel updatedProject
            in
            ( { outerModel | sharedModel = updatedSharedModel }, Cmd.none )
                |> mapToOuterMsg

        ReceiveConsoleUrl url ->
            Rest.Nova.receiveConsoleUrl sharedModel project server url
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveDeleteServer errorContext (Err httpError) ->
            let
                ( updatedProject, deleteErrorContext ) =
                    if httpError.error == Http.BadStatus 404 then
                        -- The instance is already deleted.
                        ( project
                        , { errorContext
                            | level = ErrorDebug
                            , actionContext =
                                errorContext.actionContext
                                    ++ " -- 404 means the "
                                    ++ sharedModel.viewContext.localization.virtualComputer
                                    ++ " has already been deleted"
                          }
                        )

                    else if Server.requestOutcomeUnknown httpError then
                        -- The instance may be deleting. Keep showing that, and let polling settle it.
                        let
                            projectAwaitingDelete =
                                GetterSetters.projectUpdateServerExoActions project
                                    server.osProps.uuid
                                    (\exoActions ->
                                        Server.failAction httpError
                                            sharedModel.clientCurrentTime
                                            server.osProps.details.openstackStatus
                                            { exoActions | targetOpenstackStatus = Server.deleteTargetOpenstackStatus }
                                    )
                        in
                        ( projectAwaitingDelete
                        , hintIfAwaitingConfirmation
                            (GetterSetters.getServerExoActions projectAwaitingDelete server.osProps.uuid)
                            errorContext
                        )

                    else
                        let
                            oldExoProps =
                                server.exoProps

                            projectWithServer =
                                GetterSetters.projectUpdateServer project
                                    { server | exoProps = { oldExoProps | deletionAttempted = False } }
                        in
                        ( GetterSetters.projectUpdateServerExoActions projectWithServer
                            server.osProps.uuid
                            (Server.failAction httpError sharedModel.clientCurrentTime server.osProps.details.openstackStatus)
                        , errorContext
                        )
            in
            processProjectSynchronousApiError
                (GetterSetters.modelUpdateProject sharedModel updatedProject)
                deleteErrorContext
                httpError
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveDeleteServer _ (Ok ()) ->
            let
                recordSets : List OpenStack.DnsRecordSet.DnsRecordSet
                recordSets =
                    Helpers.sanitizeHostname server.osProps.name
                        |> Maybe.map
                            (\hostname ->
                                GetterSetters.getServerDnsRecordSets project server.osProps.uuid
                                    |> List.filter (\{ name, zone_name } -> hostname ++ "." ++ zone_name == name)
                            )
                        |> Maybe.withDefault []

                newProject =
                    let
                        oldExoProps =
                            server.exoProps

                        newExoProps =
                            { oldExoProps | deletionAttempted = True }

                        newServer =
                            { server | exoProps = newExoProps }
                    in
                    GetterSetters.projectUpdateServer project newServer

                newOuterModel =
                    { outerModel | sharedModel = GetterSetters.modelUpdateProject sharedModel newProject }
            in
            ( newOuterModel
            , Cmd.batch
                [ case outerModel.viewState of
                    ProjectView projectId (ServerDetail pageModel) ->
                        if pageModel.serverUuid == server.osProps.uuid then
                            Route.pushUrl sharedModel.viewContext (Route.ProjectRoute projectId Route.ProjectOverview)

                        else
                            Cmd.none

                    _ ->
                        Cmd.none
                , recordSets
                    |> List.map (Rest.Designate.requestDeleteRecordSet ErrorDebug project)
                    |> Cmd.batch
                    |> Cmd.map SharedMsg
                ]
            )

        ReceiveCreateServerFloatingIp byAutomatic errorContext result ->
            case result of
                Ok ip ->
                    let
                        ( newSharedModel, cmd ) =
                            Rest.Neutron.receiveCreateFloatingIp sharedModel project (Just server) ip

                        maybeZone =
                            GetterSetters.getDefaultZone project sharedModel.viewContext

                        maybeHostname =
                            Helpers.sanitizeHostname server.osProps.name

                        createRecordsetCmd =
                            -- Associate the server's floating IP with a DNS record. (#1081)
                            case ( maybeZone, maybeHostname ) of
                                ( Just zone, Just hostname ) ->
                                    Rest.Designate.requestCreateRecordSetIfNotExists ErrorDebug
                                        project
                                        { zone_id = zone.zone_id
                                        , name = hostname ++ "." ++ zone.zone_name
                                        , type_ = OpenStack.DnsRecordSet.ARecord
                                        , records = Set.singleton ip.address
                                        , description =
                                            String.join " "
                                                [ "Created for"
                                                , sharedModel.viewContext.localization.virtualComputer
                                                , server.osProps.name
                                                ]
                                        , ttl = Nothing
                                        }

                                _ ->
                                    Cmd.none
                    in
                    ( newSharedModel, Cmd.batch [ cmd, createRecordsetCmd ] )
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Err httpErrorWithBody ->
                    if
                        Helpers.floatingIpRefusalSettlesAutomatic byAutomatic
                            (GetterSetters.getServerPorts project server.osProps.uuid |> List.concatMap .fixedIps)
                            httpErrorWithBody
                    then
                        -- Neutron found no router from the instance's subnet to the external network, and the instance
                        -- has a public address, so Automatic's guess that it needs a floating IP was wrong. Settle on
                        -- none, and only log the error.
                        let
                            oldExoProps =
                                server.exoProps

                            newSharedModel =
                                GetterSetters.modelUpdateProject sharedModel <|
                                    GetterSetters.projectUpdateServer project
                                        { server | exoProps = { oldExoProps | floatingIpCreationOption = HelperTypes.DoNotUseFloatingIp } }
                        in
                        processProjectSynchronousApiError newSharedModel { errorContext | level = ErrorDebug } httpErrorWithBody
                            |> mapToOuterMsg
                            |> mapToOuterModel outerModel

                    else
                        let
                            newErrorContext =
                                if GetterSetters.serverPresentNotDeleting sharedModel server.osProps.uuid then
                                    errorContext

                                else
                                    { errorContext | level = ErrorDebug }
                        in
                        processProjectSynchronousApiError sharedModel newErrorContext httpErrorWithBody
                            |> mapToOuterMsg
                            |> mapToOuterModel outerModel

        ReceiveAssignServerFloatingIp floatingIp ->
            let
                newProject =
                    processNewFloatingIp sharedModel.clientCurrentTime project floatingIp

                maybeZone =
                    GetterSetters.getDefaultZone project sharedModel.viewContext

                createRecordsetCmd =
                    -- Associate the server's floating IP with a DNS record. (#1081)
                    case maybeZone of
                        Just zone ->
                            Helpers.sanitizeHostname server.osProps.name
                                |> Maybe.map
                                    (\hostname ->
                                        Rest.Designate.requestCreateRecordSetIfNotExists ErrorDebug
                                            project
                                            { zone_id = zone.zone_id
                                            , name = hostname ++ "." ++ zone.zone_name
                                            , type_ = OpenStack.DnsRecordSet.ARecord
                                            , records = Set.singleton floatingIp.address
                                            , description =
                                                String.join " "
                                                    [ "Created for"
                                                    , sharedModel.viewContext.localization.virtualComputer
                                                    , server.osProps.name
                                                    ]
                                            , ttl = Nothing
                                            }
                                    )
                                |> Maybe.withDefault Cmd.none

                        _ ->
                            Cmd.none

                newSharedModel =
                    GetterSetters.modelUpdateProject sharedModel newProject
            in
            ( newSharedModel, createRecordsetCmd )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveServerPassphrase passphrase ->
            if String.isEmpty passphrase then
                ( outerModel, Cmd.none )

            else
                let
                    cmd =
                        case server.exoProps.serverOrigin of
                            ServerNotFromExo ->
                                Cmd.none

                            ServerFromExo serverFromExoProps ->
                                if serverFromExoProps.exoServerVersion >= 1 then
                                    let
                                        tag =
                                            "exoPw:" ++ passphrase
                                    in
                                    Cmd.batch
                                        [ OSServerTags.requestCreateServerTag project server.osProps.uuid tag
                                        , OSServerPassword.requestClearServerPassword project server.osProps.uuid
                                        ]

                                else
                                    Cmd.none
                in
                ( outerModel, cmd )
                    |> mapToOuterMsg

        ReceiveSetServerName errorContext result ->
            case result of
                Err e ->
                    processProjectSynchronousApiError sharedModel errorContext e
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Ok actualNewServerName ->
                    let
                        oldOsProps =
                            server.osProps

                        newOsProps =
                            { oldOsProps | name = actualNewServerName }

                        newServer =
                            { server | osProps = newOsProps }

                        newProject =
                            GetterSetters.projectUpdateServer project newServer

                        newOuterModel =
                            { outerModel | sharedModel = GetterSetters.modelUpdateProject sharedModel newProject }

                        -- Later, maybe: Check that newServerName == actualNewServerName
                    in
                    updateUnderlying (ServerDetailMsg <| Page.ServerDetail.GotServerNamePendingConfirmation Nothing)
                        newOuterModel

        ReceiveSetServerMetadata intendedMetadataItem errorContext result ->
            case result of
                Err e ->
                    -- Error from API
                    processProjectSynchronousApiError sharedModel errorContext e
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Ok newServerMetadata ->
                    -- Update the model after ensuring the intended metadata item was actually added
                    if List.member intendedMetadataItem newServerMetadata then
                        let
                            oldServerDetails =
                                server.osProps.details

                            newServerDetails =
                                { oldServerDetails | metadata = newServerMetadata }

                            oldOsProps =
                                server.osProps

                            newOsProps =
                                { oldOsProps | details = newServerDetails }

                            newServer =
                                { server | osProps = newOsProps }

                            newProject =
                                GetterSetters.projectUpdateServer project newServer

                            newSharedModel =
                                GetterSetters.modelUpdateProject sharedModel newProject
                        in
                        ( newSharedModel, Cmd.none )
                            |> mapToOuterMsg
                            |> mapToOuterModel outerModel

                    else
                        -- This is bonkers, throw an error
                        processProjectStringError
                            sharedModel
                            errorContext
                            "The metadata items returned by OpenStack did not include the metadata item that we tried to set."
                            |> mapToOuterMsg
                            |> mapToOuterModel outerModel

        ReceiveDeleteServerMetadata metadataKey errorContext result ->
            case result of
                Err e ->
                    -- Error from API
                    processProjectSynchronousApiError sharedModel errorContext e
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

                Ok _ ->
                    let
                        oldServerDetails =
                            server.osProps.details

                        newServerDetails =
                            { oldServerDetails | metadata = List.filter (\i -> i.key /= metadataKey) oldServerDetails.metadata }

                        oldOsProps =
                            server.osProps

                        newOsProps =
                            { oldOsProps | details = newServerDetails }

                        newServer =
                            { server | osProps = newOsProps }

                        newProject =
                            GetterSetters.projectUpdateServer project newServer

                        newSharedModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    ( newSharedModel, Cmd.none )
                        |> mapToOuterModel outerModel

        ReceiveGuacamoleAuthToken result ->
            let
                errorContext =
                    ErrorContext
                        "Receive a response from Guacamole auth token API"
                        ErrorDebug
                        Nothing

                sharedModelUpdateGuacProps : ServerFromExoProps -> GuacTypes.LaunchedWithGuacProps -> SharedModel
                sharedModelUpdateGuacProps exoOriginProps guacProps =
                    let
                        newOriginProps =
                            { exoOriginProps | guacamoleStatus = GuacTypes.LaunchedWithGuacamole guacProps }

                        oldExoProps =
                            server.exoProps

                        newExoProps =
                            { oldExoProps | serverOrigin = ServerFromExo newOriginProps }

                        newServer =
                            { server | exoProps = newExoProps }

                        newProject =
                            GetterSetters.projectUpdateServer project newServer
                    in
                    GetterSetters.modelUpdateProject sharedModel newProject
            in
            case server.exoProps.serverOrigin of
                ServerFromExo exoOriginProps ->
                    case exoOriginProps.guacamoleStatus of
                        GuacTypes.LaunchedWithGuacamole oldGuacProps ->
                            let
                                newGuacProps =
                                    case result of
                                        Ok tokenValue ->
                                            if
                                                List.member server.osProps.details.openstackStatus
                                                    [ OSTypes.ServerActive, OSTypes.ServerVerifyResize ]
                                            then
                                                { oldGuacProps
                                                    | authToken =
                                                        RDPP.RemoteDataPlusPlus
                                                            (RDPP.DoHave
                                                                tokenValue
                                                                sharedModel.clientCurrentTime
                                                            )
                                                            (RDPP.NotLoading Nothing)
                                                }

                                            else
                                                -- Server is not active, this token won't work, so we don't store it
                                                { oldGuacProps
                                                    | authToken =
                                                        RDPP.empty
                                                }

                                        Err e ->
                                            { oldGuacProps
                                                | authToken =
                                                    RDPP.RemoteDataPlusPlus
                                                        oldGuacProps.authToken.data
                                                        (RDPP.NotLoading (Just ( e, sharedModel.clientCurrentTime )))
                                            }
                            in
                            ( sharedModelUpdateGuacProps
                                exoOriginProps
                                newGuacProps
                            , Cmd.none
                            )
                                |> mapToOuterMsg
                                |> mapToOuterModel outerModel

                        GuacTypes.NotLaunchedWithGuacamole ->
                            processProjectStringError
                                sharedModel
                                errorContext
                                "Server does not appear to have been launched with Guacamole support"
                                |> mapToOuterMsg
                                |> mapToOuterModel outerModel

                ServerNotFromExo ->
                    processProjectStringError
                        sharedModel
                        errorContext
                        "Server does not appear to have been launched from Exosphere"
                        |> mapToOuterMsg
                        |> mapToOuterModel outerModel

        RequestServerAction action ->
            let
                ( newProject, cmd ) =
                    requestServerAction project server action
            in
            ( GetterSetters.modelUpdateProject sharedModel newProject, cmd )
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        ReceiveConsoleLog errorContext result ->
            case server.exoProps.serverOrigin of
                ServerNotFromExo ->
                    ( outerModel, Cmd.none )

                ServerFromExo exoOriginProps ->
                    let
                        ( oldExoSetupStatus, oldTimestamp ) =
                            case exoOriginProps.exoSetupStatus.data of
                                RDPP.DontHave ->
                                    ( ExoSetupUnknown, Nothing )

                                RDPP.DoHave s _ ->
                                    s

                        ( newExoSetupStatusRDPP, exoSetupStatusMetadataCmd ) =
                            case result of
                                Err httpError ->
                                    ( RDPP.RemoteDataPlusPlus
                                        exoOriginProps.exoSetupStatus.data
                                        (RDPP.NotLoading (Just ( httpError, sharedModel.clientCurrentTime )))
                                    , Cmd.none
                                    )

                                Ok consoleLog ->
                                    let
                                        ( newExoSetupStatus, newTimestamp ) =
                                            if oldExoSetupStatus == ExoSetupComplete then
                                                ( oldExoSetupStatus, oldTimestamp )

                                            else
                                                Helpers.ExoSetupStatus.parseConsoleLogExoSetupStatus
                                                    ( oldExoSetupStatus, oldTimestamp )
                                                    consoleLog
                                                    server.osProps.details.created
                                                    sharedModel.clientCurrentTime

                                        cmd =
                                            if newExoSetupStatus == oldExoSetupStatus then
                                                Cmd.none

                                            else
                                                let
                                                    metadataItem =
                                                        OSTypes.MetadataItem
                                                            "exoSetup"
                                                            (Helpers.ExoSetupStatus.encodeMetadataItem newExoSetupStatus newTimestamp)
                                                in
                                                Rest.Nova.requestSetServerMetadata project server.osProps.uuid metadataItem
                                    in
                                    ( RDPP.RemoteDataPlusPlus
                                        (RDPP.DoHave
                                            ( newExoSetupStatus, newTimestamp )
                                            sharedModel.clientCurrentTime
                                        )
                                        (RDPP.NotLoading Nothing)
                                    , cmd
                                    )

                        newResourceUsage =
                            case result of
                                Err httpError ->
                                    RDPP.RemoteDataPlusPlus
                                        exoOriginProps.resourceUsage.data
                                        (RDPP.NotLoading (Just ( httpError, sharedModel.clientCurrentTime )))

                                Ok consoleLog ->
                                    RDPP.RemoteDataPlusPlus
                                        (RDPP.DoHave
                                            (Helpers.ServerResourceUsage.parseConsoleLog
                                                consoleLog
                                                (RDPP.withDefault
                                                    Types.ServerResourceUsage.emptyResourceUsageHistory
                                                    exoOriginProps.resourceUsage
                                                )
                                            )
                                            sharedModel.clientCurrentTime
                                        )
                                        (RDPP.NotLoading Nothing)

                        newWorkflowToken : CustomWorkflow -> CustomWorkflowTokenRDPP
                        newWorkflowToken currentWorkflow =
                            case result of
                                Err httpError ->
                                    RDPP.RemoteDataPlusPlus
                                        RDPP.DontHave
                                        (RDPP.NotLoading (Just ( httpError, sharedModel.clientCurrentTime )))

                                Ok consoleLog ->
                                    let
                                        maybeParsedToken =
                                            Helpers.parseConsoleLogForWorkflowToken consoleLog
                                    in
                                    case maybeParsedToken of
                                        Just parsedToken ->
                                            RDPP.RemoteDataPlusPlus
                                                (RDPP.DoHave
                                                    parsedToken
                                                    sharedModel.clientCurrentTime
                                                )
                                                (RDPP.NotLoading Nothing)

                                        Nothing ->
                                            currentWorkflow.authToken

                        newWorkflowStatus : ServerCustomWorkflowStatus
                        newWorkflowStatus =
                            case exoOriginProps.customWorkflowStatus of
                                NotLaunchedWithCustomWorkflow ->
                                    exoOriginProps.customWorkflowStatus

                                LaunchedWithCustomWorkflow customWorkflow ->
                                    LaunchedWithCustomWorkflow { customWorkflow | authToken = newWorkflowToken customWorkflow }

                        newOriginProps =
                            { exoOriginProps
                                | resourceUsage = newResourceUsage
                                , exoSetupStatus = newExoSetupStatusRDPP
                                , customWorkflowStatus = newWorkflowStatus
                            }

                        oldExoProps =
                            server.exoProps

                        newExoProps =
                            { oldExoProps | serverOrigin = ServerFromExo newOriginProps }

                        newServer =
                            { server | exoProps = newExoProps }

                        newProject =
                            GetterSetters.projectUpdateServer project newServer

                        newSharedModel =
                            GetterSetters.modelUpdateProject sharedModel newProject
                    in
                    case result of
                        Err httpError ->
                            processProjectSynchronousApiError newSharedModel errorContext httpError
                                |> mapToOuterMsg
                                |> mapToOuterModel outerModel

                        Ok _ ->
                            ( newSharedModel, exoSetupStatusMetadataCmd )
                                |> mapToOuterMsg
                                |> mapToOuterModel outerModel

        SetMinimumServerInteractivity interactivity ->
            let
                newProject =
                    GetterSetters.projectUpdateServer project { server | interaction = Interactivity.maximum interactivity server.interaction }

                newSharedModel =
                    GetterSetters.modelUpdateProject sharedModel newProject
            in
            ( newSharedModel, Cmd.none )
                |> mapToOuterModel outerModel


processNewFloatingIp : Time.Posix -> Project -> OSTypes.FloatingIp -> Project
processNewFloatingIp time project floatingIp =
    let
        otherIps =
            project.floatingIps
                |> RDPP.withDefault []
                |> List.filter (\i -> i.uuid /= floatingIp.uuid)

        newIps =
            floatingIp :: otherIps
    in
    { project
        | floatingIps =
            RDPP.RemoteDataPlusPlus
                (RDPP.DoHave newIps time)
                (RDPP.NotLoading Nothing)
    }


{-| Tells the login screen that a login landed on a project already held.

Two things have to be true before anything is written. The token has to have been asked for by the
user, since a refresh lands here on a timer and has nothing to report; and the login screen has to
be what the user is looking at, since a page that is not on screen has no message to show. The
first is the real test and the second is a belt on top of it: without the first, a refresh that
completed while the user sat on the login screen adding a second account would tell them a project
they had not asked for was already added.

-}
noteProjectAlreadyAdded : HelperTypes.TokenRequestOrigin -> String -> OuterModel -> ( OuterModel, Cmd OuterMsg )
noteProjectAlreadyAdded origin projectName outerModel =
    case outerModel.viewState of
        NonProjectView (Login (LoginOpenstack pageModel)) ->
            ( { outerModel
                | viewState =
                    NonProjectView <|
                        Login <|
                            LoginOpenstack (Page.LoginOpenstack.noteProjectAlreadyAdded origin projectName pageModel)
              }
            , Cmd.none
            )

        _ ->
            case origin of
                HelperTypes.CredentialFileLogin ->
                    let
                        sharedModel =
                            outerModel.sharedModel
                    in
                    ( { outerModel
                        | sharedModel =
                            { sharedModel
                                | deferredCredentialFileAlreadyAddedProjects =
                                    State.LoginChain.addNotice projectName sharedModel.deferredCredentialFileAlreadyAddedProjects
                            }
                      }
                    , Cmd.none
                    )

                _ ->
                    ( outerModel, Cmd.none )


startNextLoginIntent : OuterModel -> ( OuterModel, Cmd OuterMsg )
startNextLoginIntent outerModel =
    case State.LoginChain.popNext outerModel.sharedModel.pendingLoginIntents of
        ( Just nextIntent, remainingIntents ) ->
            let
                sharedModel =
                    outerModel.sharedModel

                correctedIntent =
                    { nextIntent | authUrl = State.Auth.authUrlWithPortAndVersion nextIntent.authUrl }
            in
            ( { outerModel
                | sharedModel =
                    { sharedModel
                        | pendingLoginIntents = remainingIntents
                        , activeLoginIntent = Just correctedIntent
                    }
              }
            , Rest.Keystone.requestCredentialFileLoginToken sharedModel.cloudCorsProxyUrl sharedModel.loginChainGeneration Nothing correctedIntent
                |> Cmd.map SharedMsg
            )

        ( Nothing, _ ) ->
            ( outerModel
            , case outerModel.viewState of
                NonProjectView (Home _) ->
                    Cmd.none

                _ ->
                    Route.pushUrl outerModel.sharedModel.viewContext Route.Home
            )


finishScopedTokenRequest : HelperTypes.TokenRequestOrigin -> OuterModel -> ( OuterModel, Cmd OuterMsg )
finishScopedTokenRequest origin outerModel =
    case origin of
        HelperTypes.CredentialFileLogin ->
            startNextLoginIntent outerModel

        _ ->
            ( outerModel, Route.pushUrl outerModel.sharedModel.viewContext Route.Home )


continueCredentialFileChainAfter : HelperTypes.TokenRequestOrigin -> OuterModel -> ( OuterModel, Cmd OuterMsg )
continueCredentialFileChainAfter origin outerModel =
    case origin of
        HelperTypes.CredentialFileLogin ->
            startNextLoginIntent outerModel

        _ ->
            ( outerModel, Cmd.none )


releaseHeldToken : OSTypes.KeystoneUrl -> OSTypes.ProjectUuid -> OuterModel -> ( OuterModel, Cmd OuterMsg )
releaseHeldToken keystoneUrl projectUuid outerModel =
    let
        sharedModel =
            outerModel.sharedModel
    in
    ( { outerModel
        | sharedModel =
            { sharedModel
                | heldLoginTokens = State.LoginChain.releaseHeldToken keystoneUrl projectUuid sharedModel.heldLoginTokens
            }
      }
    , Cmd.none
    )


abandonCredentialFileLoginChainIfSelectingRegions : OuterModel -> OuterModel
abandonCredentialFileLoginChainIfSelectingRegions outerModel =
    case outerModel.viewState of
        NonProjectView (SelectProjectRegions _) ->
            { outerModel | sharedModel = State.LoginChain.abandonCredentialFileChain outerModel.sharedModel }

        _ ->
            outerModel


removeUnscopedProject : OSTypes.KeystoneUrl -> OSTypes.ProjectUuid -> OuterModel -> ( OuterModel, Cmd OuterMsg )
removeUnscopedProject keystoneUrl projectUuid outerModel =
    case GetterSetters.unscopedProviderLookup outerModel.sharedModel keystoneUrl of
        Nothing ->
            ( outerModel, Cmd.none )

        Just unscopedProvider ->
            case unscopedProvider.projectsAvailable.data of
                RDPP.DoHave projectsAvailable _ ->
                    let
                        newProjectsAvailable =
                            projectsAvailable
                                |> List.filter (\p -> p.project.uuid /= projectUuid)

                        newUnscopedProvider =
                            { unscopedProvider
                                | projectsAvailable =
                                    RDPP.setData
                                        (RDPP.DoHave newProjectsAvailable outerModel.sharedModel.clientCurrentTime)
                                        unscopedProvider.projectsAvailable
                            }

                        oldSharedModel =
                            outerModel.sharedModel

                        newSharedModel =
                            -- Remove unscoped provider if there are no projects left in it
                            if
                                newUnscopedProvider.projectsAvailable
                                    |> RDPP.withDefault []
                                    |> List.isEmpty
                            then
                                { oldSharedModel
                                    | unscopedProviders =
                                        List.filter
                                            (\p -> p.authUrl /= unscopedProvider.authUrl)
                                            outerModel.sharedModel.unscopedProviders
                                }

                            else
                                GetterSetters.modelUpdateUnscopedProvider oldSharedModel newUnscopedProvider
                    in
                    ( { outerModel | sharedModel = newSharedModel }, Cmd.none )

                _ ->
                    ( outerModel, Cmd.none )


createProject : OSTypes.KeystoneUrl -> Maybe OSTypes.ApplicationCredential -> OSTypes.ScopedAuthToken -> OSTypes.RegionId -> OuterModel -> ( OuterModel, Cmd OuterMsg )
createProject keystoneUrl maybeAppCredential token regionId outerModel =
    let
        { sharedModel } =
            outerModel

        { viewContext } =
            sharedModel

        processError : String -> ( OuterModel, Cmd OuterMsg )
        processError error =
            State.Error.processStringError
                outerModel.sharedModel
                (ErrorContext
                    ("Create " ++ viewContext.localization.unitOfTenancy)
                    ErrorCrit
                    Nothing
                )
                error
                |> mapToOuterMsg
                |> mapToOuterModel outerModel

        endpointsResult =
            Helpers.serviceCatalogToEndpoints token.catalog (Just regionId)

        maybeUnscopedProvider =
            GetterSetters.unscopedProviderLookup outerModel.sharedModel keystoneUrl

        maybeRegion =
            case
                maybeUnscopedProvider
                    |> Maybe.andThen (\provider -> GetterSetters.unscopedRegionLookup provider regionId)
            of
                Just region ->
                    Just region

                Nothing ->
                    token.catalog
                        |> List.concatMap .endpoints
                        |> List.Extra.find (\endpoint -> endpoint.regionId == regionId)
                        |> Maybe.map (\_ -> OSTypes.Region regionId "")
    in
    case ( endpointsResult, maybeRegion ) of
        ( Ok endpoints, Just region ) ->
            let
                maybeDescription =
                    maybeUnscopedProvider
                        |> Maybe.andThen (\provider -> GetterSetters.unscopedProjectLookup provider token.project.uuid)
                        |> Maybe.andThen .description
            in
            createProject_ outerModel maybeAppCredential maybeDescription token region endpoints

        ( Err e, _ ) ->
            processError e

        ( _, Nothing ) ->
            processError ("Could not look up Keystone " ++ viewContext.localization.openstackSharingKeystoneWithAnother ++ " with ID " ++ regionId)


createProject_ : OuterModel -> Maybe OSTypes.ApplicationCredential -> Maybe OSTypes.ProjectDescription -> OSTypes.ScopedAuthToken -> OSTypes.Region -> Endpoints -> ( OuterModel, Cmd OuterMsg )
createProject_ outerModel maybeAppCredential description authToken region endpoints =
    let
        projectSecret =
            case maybeAppCredential of
                Just appCredential ->
                    ApplicationCredential appCredential

                Nothing ->
                    NoProjectSecret

        newProject : Project
        newProject =
            { secret = projectSecret
            , auth = authToken
            , region = Just region

            -- Maybe todo, eliminate parallel data structures in auth and endpoints?
            , endpoints = endpoints
            , description = description
            , images = RDPP.RemoteDataPlusPlus RDPP.DontHave RDPP.Loading
            , servers = RDPP.RemoteDataPlusPlus RDPP.DontHave RDPP.Loading
            , serverEvents = Dict.empty
            , serverExoActions = Dict.empty
            , serverSecurityGroups = Dict.empty
            , serverVolumeAttachments = Dict.empty
            , serverVolumeActions = Dict.empty
            , serverActionRequestQueue = Dict.empty
            , serverImages = []
            , flavors = RDPP.empty
            , keypairs = RDPP.empty
            , volumes = RDPP.empty
            , volumeSnapshots = RDPP.empty
            , shares = RDPP.empty
            , shareAccessRules = Dict.empty
            , shareExportLocations = Dict.empty
            , shareTypes = RDPP.empty
            , objectStorageContainers = RDPP.empty
            , objectStorageListings = Dict.empty
            , objectStorageContainerMetadata = Dict.empty
            , ec2Credentials = RDPP.empty
            , objectStorageUploads = []
            , networks = RDPP.empty
            , autoAllocatedNetworkUuid = RDPP.empty
            , dnsRecordSets = RDPP.empty
            , floatingIps = RDPP.empty
            , ports = RDPP.empty
            , securityGroups = RDPP.empty
            , securityGroupActions = Dict.empty
            , registeredLimits = RDPP.empty
            , projectLimits = RDPP.empty
            , projectUsages = RDPP.empty
            , computeQuota = RDPP.empty
            , volumeQuota = RDPP.empty
            , networkQuota = RDPP.empty
            , shareQuota = RDPP.empty
            , jetstream2Allocations = RDPP.empty
            , knownUsernames = Dict.fromList [ ( authToken.user.uuid, authToken.user.name ) ]
            }

        newSharedModel =
            GetterSetters.modelUpdateProject outerModel.sharedModel newProject

        initialCmds =
            case maybeAppCredential of
                Just _ ->
                    [ Rest.Nova.requestServers newProject ]

                Nothing ->
                    [ Rest.Nova.requestServers newProject
                    , Rest.Keystone.requestAppCredential
                        outerModel.sharedModel.clientUuid
                        outerModel.sharedModel.clientCurrentTime
                        newProject
                    ]

        ( newNewSharedModel, newCmd ) =
            ( newSharedModel
            , Cmd.batch initialCmds
            )
                |> Helpers.pipelineCmd
                    (ApiModelHelpers.requestShares (GetterSetters.projectIdentifier newProject))
                |> Helpers.pipelineCmd
                    (ApiModelHelpers.requestVolumes (GetterSetters.projectIdentifier newProject))
                |> Helpers.pipelineCmd
                    (ApiModelHelpers.requestFloatingIps (GetterSetters.projectIdentifier newProject))
                |> Helpers.pipelineCmd
                    (ApiModelHelpers.requestPorts (GetterSetters.projectIdentifier newProject))
                |> Helpers.pipelineCmd
                    (ApiModelHelpers.requestNetworks (GetterSetters.projectIdentifier newProject))
                |> Helpers.pipelineCmd
                    (ApiModelHelpers.requestSecurityGroups (GetterSetters.projectIdentifier newProject))
                |> Helpers.pipelineCmd
                    (ApiModelHelpers.requestImages (GetterSetters.projectIdentifier newProject))
                |> Helpers.pipelineCmd
                    (ApiModelHelpers.requestRecordSets (GetterSetters.projectIdentifier newProject))
    in
    ( { outerModel | sharedModel = newNewSharedModel }
    , Cmd.map SharedMsg newCmd
    )


createUnscopedProvider : SharedModel -> OSTypes.UnscopedAuthToken -> HelperTypes.Url -> ( SharedModel, Cmd SharedMsg )
createUnscopedProvider model authToken authUrl =
    let
        newProvider =
            { authUrl = authUrl
            , token = authToken
            , projectsAvailable = RDPP.RemoteDataPlusPlus RDPP.DontHave RDPP.Loading
            , regionsAvailable = RDPP.RemoteDataPlusPlus RDPP.DontHave RDPP.Loading
            }

        newProviders =
            newProvider :: model.unscopedProviders
    in
    ( { model | unscopedProviders = newProviders }
    , Cmd.batch
        [ Rest.Keystone.requestUnscopedProjects newProvider model.cloudCorsProxyUrl
        , Rest.Keystone.requestUnscopedRegions newProvider model.cloudCorsProxyUrl
        ]
    )


requestShelveServer : Project -> Server -> { deleteFloatingIps : Bool } -> ( Project, Cmd SharedMsg )
requestShelveServer project server { deleteFloatingIps } =
    let
        newProject =
            GetterSetters.projectUpdateServerExoActions project
                server.osProps.uuid
                (\exoActions ->
                    { exoActions
                        | targetOpenstackStatus = Server.shelveTargetOpenstackStatus
                        , quotaRefreshTargetOpenstackStatus = Server.shelveQuotaRefreshTargetOpenstackStatus
                        , request = RDPP.setLoading exoActions.request
                        , unreachedTarget = Nothing
                    }
                )

        shelveCmd =
            Rest.Nova.requestShelveServer (GetterSetters.projectIdentifier newProject) newProject.endpoints.nova server.osProps.uuid

        cleanUpFloatingIpCmds =
            if deleteFloatingIps then
                let
                    errorContext : OSTypes.IpAddressUuid -> ErrorContext
                    errorContext ipUuid =
                        ErrorContext
                            ("delete floating IP address with UUID " ++ ipUuid)
                            ErrorDebug
                            Nothing

                    deleteFloatingIpCmds =
                        GetterSetters.getServerFloatingIps project server.osProps.uuid
                            |> List.map .uuid
                            |> List.map
                                (\ipUuid ->
                                    Rest.Neutron.requestDeleteFloatingIp project (errorContext ipUuid) ipUuid
                                )

                    deleteRecordSetsCmds =
                        Helpers.sanitizeHostname server.osProps.name
                            |> Maybe.map
                                (\hostname ->
                                    GetterSetters.getServerDnsRecordSets project server.osProps.uuid
                                        |> List.filter (\{ name, zone_name } -> hostname ++ "." ++ zone_name == name)
                                )
                            |> Maybe.withDefault []
                            |> List.map (Rest.Designate.requestDeleteRecordSet ErrorDebug project)
                in
                deleteFloatingIpCmds ++ deleteRecordSetsCmds

            else
                []
    in
    ( newProject
    , Cmd.batch
        [ shelveCmd
        , Cmd.batch cleanUpFloatingIpCmds
        ]
    )


requestServerAction : Project -> Server -> ServerActions.ServerAction -> ( Project, Cmd SharedMsg )
requestServerAction project server action =
    let
        oldExoProps =
            server.exoProps

        newFloatingIpOption =
            case action of
                Unshelve ->
                    -- Reset this to whatever is stored in server metadata, because we may need to re-request/re-assign a floating IP despite having previously reached the terminal state of DoNotUseFloatingIp.
                    Helpers.decodeFloatingIpOption server.osProps.details

                _ ->
                    oldExoProps.floatingIpCreationOption

        newServer =
            Server server.osProps
                { oldExoProps
                    | floatingIpCreationOption = newFloatingIpOption
                }
                server.interaction

        updatedProject =
            GetterSetters.projectUpdateServerExoActions project
                server.osProps.uuid
                (\exoActions ->
                    { exoActions
                        | targetOpenstackStatus = Server.serverActionTargetOpenstackStatus action
                        , quotaRefreshTargetOpenstackStatus = Server.serverActionQuotaRefreshTargetOpenstackStatus action
                        , request = RDPP.setLoading exoActions.request
                        , unreachedTarget = Nothing
                    }
                )

        newProject =
            GetterSetters.projectUpdateServer updatedProject newServer

        ( newNewProject, floatingIpCmd ) =
            case action of
                Unshelve ->
                    GoalServer.requestFloatingIp newProject newServer

                _ ->
                    ( newProject, Cmd.none )
    in
    ( newNewProject
    , Cmd.batch
        [ Rest.Nova.requestDoAction newProject server.osProps.uuid action
        , floatingIpCmd
        ]
    )


{-| Tell the user Exosphere will check the outcome, but only when it will: an action with no status to wait for, or
one the server is already in, cannot be confirmed by polling.
-}
hintIfAwaitingConfirmation : Server.ServerExoActions -> ErrorContext -> ErrorContext
hintIfAwaitingConfirmation exoActions errorContext =
    if Server.isAwaitingConfirmation exoActions then
        { errorContext
            | recoveryHint =
                Just "OpenStack may still have received this request. Exosphere will check the status and show whether it took effect."
        }

    else
        errorContext


requestDeleteServer : Project -> OSTypes.ServerUuid -> Bool -> ( Project, Cmd SharedMsg )
requestDeleteServer project serverUuid retainFloatingIps =
    case GetterSetters.serverLookup project serverUuid of
        Nothing ->
            -- Server likely deleted already, do nothing
            ( project, Cmd.none )

        Just server ->
            let
                oldExoProps =
                    server.exoProps

                newServer =
                    { server | exoProps = { oldExoProps | deletionAttempted = True } }

                deleteFloatingIpCmds =
                    if retainFloatingIps then
                        []

                    else
                        let
                            errorContext : OSTypes.IpAddressUuid -> ErrorContext
                            errorContext ipUuid =
                                ErrorContext
                                    ("delete floating IP address with UUID " ++ ipUuid)
                                    ErrorDebug
                                    Nothing
                        in
                        GetterSetters.getServerFloatingIps project server.osProps.uuid
                            |> List.map .uuid
                            |> List.map
                                (\ipUuid ->
                                    Rest.Neutron.requestDeleteFloatingIp project (errorContext ipUuid) ipUuid
                                )

                newProject =
                    GetterSetters.projectUpdateServer project newServer
            in
            ( newProject
            , Cmd.batch
                [ Rest.Nova.requestDeleteServer
                    (GetterSetters.projectIdentifier newProject)
                    newProject.endpoints.nova
                    newServer.osProps.uuid
                , Cmd.batch deleteFloatingIpCmds
                ]
            )
