module Page.ServerCreate exposing (KeypairCheck(..), LeftOutOfLink(..), Model, Msg(..), applyFormFields, awaitingNetworks, externalNetworkNoticeText, floatingIpOptionForNetwork, forgetChangedLinkCopy, formFields, init, keypairCheck, linkCopyMessage, routeParams, routeParamsWithKeypair, shareParams, sharedLinkLeavesOut, update, view, withDefaultKeypair, withDefaultSecurityGroup, withFormDefault, withFormDefaults, withLinkCopy, withOfferedFloatingIp, withRootDiskChoice, withRootDiskDefault)

import Dict exposing (Dict)
import Element
import Element.Background as Background
import Element.Border as Border
import Element.Events as Events
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import FeatherIcons as Icons
import FormatNumber
import FormatNumber.Locales exposing (Decimals(..))
import Helpers.FlavorLimits as FlavorLimits
import Helpers.Formatting exposing (humanCount)
import Helpers.GetterSetters as GetterSetters exposing (isDefaultSecurityGroup)
import Helpers.Helpers as Helpers
import Helpers.Image exposing (detectImageOperatingSystem)
import Helpers.List exposing (duplicatedValuesBy)
import Helpers.Random as RandomHelper
import Helpers.RemoteDataPlusPlus as RDPP
import Helpers.String
import Helpers.Units
import Helpers.Validation as Validation
import Helpers.ValidationResult
import Html.Attributes
import Maybe
import OpenStack.Quotas as OSQuotas
import OpenStack.ServerNameValidator exposing (serverNameValidator)
import OpenStack.Types as OSTypes exposing (securityGroupExoTags, securityGroupTaggedAs)
import Page.QuotaUsage
import Page.SecurityGroupRulesTable as SecurityGroupRulesTable
import Ports
import Process
import Rest.Naming
import Route
import ServerDeploy exposing (cloudInitUserDataTemplate)
import Style.Helpers as SH
import Style.Types as ST
import Style.Widgets.Alert as Alert
import Style.Widgets.Button as Button
import Style.Widgets.CopyableText exposing (copyableTextAccessory)
import Style.Widgets.Icon as Icon exposing (featherIcon)
import Style.Widgets.Link as Link
import Style.Widgets.NumericTextInput.NumericTextInput as NumericTextInput exposing (numericTextInput)
import Style.Widgets.NumericTextInput.Types exposing (NumericTextInput(..), NumericTextInputParams)
import Style.Widgets.Select
import Style.Widgets.Spacer exposing (spacer)
import Style.Widgets.Spinner as Spinner
import Style.Widgets.Tag as Tag
import Style.Widgets.Text as Text exposing (TextVariant(..))
import Style.Widgets.ToggleTip
import Style.Widgets.Validation exposing (FormErrorLevel(..), invalidMessage, validMessage, warningMessage)
import Task
import Time
import Types.Error exposing (HttpErrorWithBody)
import Types.HelperTypes as HelperTypes
    exposing
        ( FloatingIpAssignmentStatus(..)
        , FloatingIpOption(..)
        , FloatingIpReuseOption(..)
        , SelectedFlavor(..)
        )
import Types.Project exposing (Project, ProjectSecret(..))
import Types.Server exposing (NewServerNetworkOptions(..), Server)
import Types.SharedModel exposing (SharedModel)
import Types.SharedMsg as SharedMsg
import View.Forms as Forms exposing (Resource(..))
import View.Helpers as VH exposing (edges)
import View.Types
import Widget


type alias Model =
    HelperTypes.CreateServerPageModel


type Msg
    = GotServerName String
    | GotChooseRandomServerName
    | GotRandomServerName String
    | GotCount Int
    | GotCreateServerButtonPressed OSTypes.NetworkUuid OSTypes.FlavorId
    | GotFlavorId OSTypes.FlavorId
    | GotVolSizeTextInput (Maybe NumericTextInput)
    | GotUserDataTemplate String
    | GotNetworks
    | GotFlavorsImagesOrVolumeQuota
    | GotNetworkUuid (Maybe OSTypes.NetworkUuid)
    | GotAutoAllocatedNetwork OSTypes.NetworkUuid
    | GotShowAdvancedOptions Bool
    | GotKeypairName (Maybe String)
    | GotKeypairs
    | GotFloatingIps
    | GotSecurityGroups (List OSTypes.SecurityGroup)
    | GotSecurityGroupUuid (Maybe OSTypes.SecurityGroupUuid)
    | GotDeployGuacamole (Maybe Bool)
    | GotDeployDesktopEnvironment Bool
    | GotInstallOperatingSystemUpdates Bool
    | GotFloatingIpCreationOption FloatingIpOption
    | GotIncludeWorkflow Bool
    | GotWorkflowRepository String
    | GotWorkflowReference String
    | GotWorkflowPath String
    | GotWorkflowInputLoseFocus
    | GotInjectOpenStackCredentials Bool
    | GotUrlWriteDue Int
    | GotCopyLinkPressed
    | GotLinkCopy HelperTypes.LinkCopy
    | SharedMsg SharedMsg.SharedMsg
    | NoOp


init : View.Types.Context -> Project -> Route.ServerCreateParams -> Model
init context project params =
    let
        withLoadedSecurityGroups model =
            case project.securityGroups.data of
                RDPP.DoHave securityGroups _ ->
                    withProjectSecurityGroups context project securityGroups model

                _ ->
                    model

        withLoadedKeypairs model =
            case project.keypairs.data of
                RDPP.DoHave _ _ ->
                    withProjectKeypairs project model

                _ ->
                    model

        withLoadedFloatingIps model =
            if RDPP.gotData project.floatingIps then
                withOfferedFloatingIp (offeredFloatingIpUuids project) model

            else
                model
    in
    initialForm context project params
        |> withFormDefaults
        |> applyFormFields (RDPP.toMaybe project.flavors) params.formFields
        |> withRootDiskDefault project
        |> withLoadedSecurityGroups
        |> withLoadedKeypairs
        |> withLoadedFloatingIps


initialForm : View.Types.Context -> Project -> Route.ServerCreateParams -> Model
initialForm context project { imageUuid, imageName, restrictFlavorIds, deployGuacamole } =
    { serverName = ""
    , imageUuid = imageUuid
    , imageName = imageName
    , restrictFlavorIds = restrictFlavorIds
    , count = 1
    , selectedFlavor = DefaultFlavorSelection
    , volSizeTextInput = Nothing
    , rootDiskChosen = False
    , userDataTemplate = cloudInitUserDataTemplate
    , networkUuid = Nothing
    , showAdvancedOptions = False
    , keypairName = initialKeypairName project
    , keypairChosen = False
    , uploadedKeypairName = Nothing
    , securityGroupUuid =
        case project.securityGroups.data of
            RDPP.DoHave securityGroups _ ->
                securityGroups
                    |> List.filter (isDefaultSecurityGroup context project)
                    |> List.head
                    |> Maybe.map .uuid

            _ ->
                Nothing
    , securityGroupFromUrl = False
    , deployGuacamole = deployGuacamole
    , deployDesktopEnvironment = False
    , installOperatingSystemUpdates = True
    , floatingIpCreationOption = HelperTypes.Automatic
    , includeWorkflow = False
    , workflowInputRepository = ""
    , workflowInputReference = ""
    , workflowInputPath = ""
    , workflowInputIsValid = Nothing
    , injectOpenStackCredentials = False
    , showFormInvalidToggleTip = False
    , createServerAttempted = False
    , randomServerName = ""
    , requestedFlavorId = Nothing
    , defaultFormFields = Dict.empty
    , urlWrite = 0
    , linkCopy = Nothing
    }


routeParams : Model -> Route.ServerCreateParams
routeParams model =
    { imageUuid = model.imageUuid
    , imageName = model.imageName
    , restrictFlavorIds = model.restrictFlavorIds
    , deployGuacamole = model.deployGuacamole
    , formFields = formFields model
    }


{-| The create page's URL with the given SSH key chosen, such as one the user has just uploaded on the
way from the form.
-}
routeParamsWithKeypair : OSTypes.KeypairName -> Route.ServerCreateParams -> Route.ServerCreateParams
routeParamsWithKeypair keypairName params =
    { params | formFields = Dict.insert keypairFormFieldKey keypairName params.formFields }


keypairFormFieldKey : String
keypairFormFieldKey =
    "keypair"


floatingIpFormFieldKey : String
floatingIpFormFieldKey =
    "floatingip"


volumeFormFieldKey : String
volumeFormFieldKey =
    {- @nonlocalized -}
    "volume"


{-| The form as a link for other people to open: `routeParams` without the user's own SSH key or a
specific floating IP. Nova looks a key up by name among the calling user's own keys, so another person
lacks it or has a different key by that name; the Compute API reference says so under Rebuild Server's
`key_name`: "Keys are owned by users", so a key is looked up "by the user calling". A floating IP holds
a single `port_id` (Networking API reference, Floating IPs), so it attaches to one instance only, and
everyone creating at once from a link naming it would contend for it. Choosing no key, and the other
floating IP options, pass on unchanged. The page's own URL keeps both, so it can differ from this link.

  - <https://docs.openstack.org/api-ref/compute/#rebuild-server-rebuild-action>
  - <https://docs.openstack.org/api-ref/network/v2/#floating-ips-floatingips>

-}
shareParams : Model -> Route.ServerCreateParams
shareParams model =
    let
        params =
            routeParams model

        notShared =
            List.filterMap identity
                [ model.keypairName |> Maybe.map (\_ -> keypairFormFieldKey)
                , case model.floatingIpCreationOption of
                    UseFloatingIp (UseExistingFloatingIp _) _ ->
                        Just floatingIpFormFieldKey

                    _ ->
                        Nothing
                ]
    in
    { params | formFields = List.foldl Dict.remove params.formFields notShared }


{-| What a link to the form doesn't pass on. The first three never go in the form's URL, since a link
would set them out of sight: cloud-init & the workflow run on the instance, & credentials are written
to it. The last two are the user's own choices that `shareParams` leaves out.
-}
type LeftOutOfLink
    = UserDataChanges
    | Workflow
    | CredentialInjection
    | OwnKeypair
    | ChosenFloatingIp


notInUrl : Model -> List LeftOutOfLink
notInUrl model =
    List.filterMap identity
        [ if model.userDataTemplate /= cloudInitUserDataTemplate then
            Just UserDataChanges

          else
            Nothing
        , if model.includeWorkflow then
            Just Workflow

          else
            Nothing
        , if model.injectOpenStackCredentials then
            Just CredentialInjection

          else
            Nothing
        ]


sharedLinkLeavesOut : Model -> List LeftOutOfLink
sharedLinkLeavesOut model =
    let
        inUrl =
            (routeParams model).formFields

        shared =
            (shareParams model).formFields

        droppedFromShare key leftOut =
            if Dict.member key inUrl && not (Dict.member key shared) then
                Just leftOut

            else
                Nothing
    in
    notInUrl model
        ++ List.filterMap identity
            [ droppedFromShare keypairFormFieldKey OwnKeypair
            , droppedFromShare floatingIpFormFieldKey ChosenFloatingIp
            ]


describeLeftOut : HelperTypes.Localization -> LeftOutOfLink -> String
describeLeftOut localization leftOut =
    case leftOut of
        UserDataChanges ->
            "your changes to the " ++ localization.cloudInitData

        Workflow ->
            "the workflow"

        CredentialInjection ->
            "writing " ++ Helpers.String.pluralize localization.credential ++ " to the " ++ localization.virtualComputer

        OwnKeypair ->
            "your " ++ localization.pkiPublicKeyForSsh

        ChosenFloatingIp ->
            "the " ++ localization.floatingIpAddress ++ " you chose"


{-| Keep a Copy form link outcome only if the form still makes the link it copied, so a result that
arrives after an edit, or after a later copy, never confirms a link the form no longer makes.
-}
withLinkCopy : String -> HelperTypes.LinkCopy -> Model -> Model
withLinkCopy currentLink linkCopy model =
    if linkCopy.requested == currentLink then
        { model | linkCopy = Just linkCopy }

    else
        model


{-| Forget the last Copy form link outcome once an edit changes the link, so undoing the edit doesn't
bring back a note about a clipboard that may since have changed. Edits that leave the link alone keep
it, and the note's description of what the link leaves out follows them.
-}
forgetChangedLinkCopy : Model -> Model -> Model
forgetChangedLinkCopy before after =
    if shareParams after == shareParams before then
        after

    else
        { after | linkCopy = Nothing }


shareLink : View.Types.Context -> Project -> Model -> String
shareLink context project model =
    Route.toAbsoluteUrl context.baseUrl
        context.urlPathPrefix
        (Route.ProjectRoute (GetterSetters.projectIdentifier project) (Route.ServerCreate (shareParams model)))


{-| The fields that differ from the form as it first opened, as the page URL carries them. A field
emptied where it first held a value is written as an empty value.
-}
formFields : Model -> Dict String String
formFields model =
    formFieldCodecs
        |> List.filterMap
            (\codec ->
                let
                    value =
                        codec.encode model
                in
                if value == Dict.get codec.key model.defaultFormFields then
                    Nothing

                else
                    Just ( codec.key, Maybe.withDefault "" value )
            )
        |> Dict.fromList


{-| Record the form as it stands as the defaults that `formFields` leaves out of the URL.
-}
withFormDefaults : Model -> Model
withFormDefaults model =
    { model | defaultFormFields = encodeFormFields model }


{-| Record the value the page has just chosen for a field, such as a network once networks load, as
that field's default, so the page's own choice stays out of the URL as it would had it been made at
`init`.
-}
withFormDefault : String -> Model -> Model
withFormDefault key model =
    { model
        | defaultFormFields =
            Dict.update key (\_ -> Dict.get key (encodeFormFields model)) model.defaultFormFields
    }


encodeFormFields : Model -> Dict String String
encodeFormFields model =
    formFieldCodecs
        |> List.filterMap (\codec -> codec.encode model |> Maybe.map (Tuple.pair codec.key))
        |> Dict.fromList


{-| Apply form fields from the page URL. Each value is a request: a count or option the form cannot
read leaves the field as it was, and a flavor waits in `requestedFlavorId` until the project's flavors
load, then falls back to the default if the form does not offer it. A security group the picker does
not offer falls back to the default once the project's groups load, in `withDefaultSecurityGroup`. A
network, key or floating IP is taken as given, even one the project lacks, for OpenStack to reject on create.

A link that changes a field under Advanced Options opens them, so that nothing the link set applies
out of sight. That includes turning Guacamole off, which the app's own links never do.

TODO: Revalidate the form as the project's networks, keys and floating IPs arrive: flag a value from
the URL that the project lacks and block Create, rather than leaving OpenStack to reject each instance.

-}
applyFormFields : Maybe (List OSTypes.Flavor) -> Dict String String -> Model -> Model
applyFormFields maybeFlavors fields model =
    let
        applied =
            List.foldl
                (\codec model_ ->
                    case Dict.get codec.key fields of
                        Just value ->
                            codec.decode maybeFlavors value model_

                        Nothing ->
                            model_
                )
                model
                formFieldCodecs

        changedAdvancedField =
            formFields applied
                |> Dict.keys
                |> List.any (\key -> List.member key advancedOptionKeys)

        guacamoleTurnedOff =
            applied.deployGuacamole == Just False
    in
    if changedAdvancedField || guacamoleTurnedOff then
        { applied | showAdvancedOptions = True }

    else
        applied


{-| The URL keys of the fields shown under Advanced Options.
-}
advancedOptionKeys : List String
advancedOptionKeys =
    [ "osupdates", "network", "floatingip" ]


{-| Record the project's default security group as the field's default, as the project's groups arrive,
and choose it unless the page URL or the user chose a group the picker offers. Any other group, such
as one in a link from another project, falls back to the default rather than failing Create or
applying while the picker shows nothing chosen.
-}
withDefaultSecurityGroup : Maybe OSTypes.SecurityGroupUuid -> List OSTypes.SecurityGroupUuid -> Model -> Model
withDefaultSecurityGroup defaultSecurityGroupUuid offeredSecurityGroupUuids model =
    let
        withDefault =
            { model | defaultFormFields = Dict.update "securitygroup" (\_ -> defaultSecurityGroupUuid) model.defaultFormFields }

        chosenGroupOffered =
            case model.securityGroupUuid of
                Just securityGroupUuid ->
                    List.member securityGroupUuid offeredSecurityGroupUuids

                Nothing ->
                    False
    in
    if chosenGroupOffered then
        withDefault

    else
        { withDefault | securityGroupUuid = defaultSecurityGroupUuid }


withProjectSecurityGroups : View.Types.Context -> Project -> List OSTypes.SecurityGroup -> Model -> Model
withProjectSecurityGroups context project securityGroups =
    let
        defaults =
            List.filter (isDefaultSecurityGroup context project) securityGroups
    in
    withDefaultSecurityGroup
        (defaults |> List.head |> Maybe.map .uuid)
        (List.map .uuid (defaults ++ List.filter (securityGroupTaggedAs securityGroupExoTags.preset) securityGroups))


{-| The project's floating IPs the form offers to reuse: those not assigned to anything.
-}
unassignedFloatingIps : Project -> List OSTypes.FloatingIp
unassignedFloatingIps project =
    project.floatingIps
        |> RDPP.withDefault []
        |> List.filter (\ip -> ip.portUuid == Nothing)


offeredFloatingIpUuids : Project -> List OSTypes.IpAddressUuid
offeredFloatingIpUuids project =
    unassignedFloatingIps project |> List.map .uuid


{-| Keep an existing floating IP the form holds only if the form offers it. Any other, such as one in a link
from another project, falls back to the default rather than failing to attach after the instance is created.
-}
withOfferedFloatingIp : List OSTypes.IpAddressUuid -> Model -> Model
withOfferedFloatingIp offeredUuids model =
    case model.floatingIpCreationOption of
        UseFloatingIp (UseExistingFloatingIp ipUuid) _ ->
            if List.member ipUuid offeredUuids then
                model

            else
                { model | floatingIpCreationOption = Automatic }

        _ ->
            model


type alias FormFieldCodec =
    { key : String
    , encode : Model -> Maybe String
    , decode : Maybe (List OSTypes.Flavor) -> String -> Model -> Model
    }


{-| Every form field the page URL carries.

Cloud-init user data, the workflow and writing OpenStack credentials to the instance are deliberately
left out: a link that set them could run arbitrary code on the new instance, or send the user's
credentials elsewhere. The workflow repository runs on the instance by design, and both it and its
reference are written unescaped into the boot script, while its picker is hidden unless experimental
features are on.

TODO: Carry them only with a design that makes the user review the values a link supplied, such as a
notice on arrival asking them to check the boot script, the workflow, and that credentials will be
written to the instance, before they create it.

-}
formFieldCodecs : List FormFieldCodec
formFieldCodecs =
    [ { key = "name"
      , encode = \model -> Just model.serverName
      , decode = \_ value model -> { model | serverName = value }
      }
    , { key = "count"
      , encode = \model -> Just (String.fromInt model.count)
      , decode =
            \_ value model ->
                case String.toInt value of
                    Just count ->
                        if count >= 1 then
                            { model | count = count }

                        else
                            model

                    Nothing ->
                        model
      }
    , { key = "flavor"
      , encode =
            \model ->
                case ( model.requestedFlavorId, model.selectedFlavor ) of
                    ( Just flavorId, _ ) ->
                        Just flavorId

                    ( Nothing, WithSelectedFlavor flavor ) ->
                        Just flavor.id

                    ( Nothing, DefaultFlavorSelection ) ->
                        Nothing
      , decode =
            \maybeFlavors value model ->
                case ( value, maybeFlavors ) of
                    ( "", _ ) ->
                        { model | selectedFlavor = DefaultFlavorSelection, requestedFlavorId = Nothing }

                    ( _, Just flavors ) ->
                        resolveRequestedFlavor flavors value model

                    ( _, Nothing ) ->
                        { model | requestedFlavorId = Just value }
      }
    , { key = volumeFormFieldKey
      , encode =
            \model ->
                model.volSizeTextInput
                    |> Maybe.map
                        (\volSize ->
                            case volSize of
                                ValidNumericTextInput size ->
                                    String.fromInt size

                                InvalidNumericTextInput text ->
                                    text

                                BlankNumericTextInput ->
                                    ""
                        )
                    -- No volume: the flavor's own root disk. An empty value is an emptied size box, as it always was.
                    |> Maybe.withDefault "none"
                    |> Just
      , decode =
            \_ value model ->
                -- Read a size as the box reads a typed one, so an empty value blocks Create rather than
                -- creating no volume. The volume quota is unknown here, so a size over it reads as valid,
                -- but it still blocks Create: it leaves the quota room for no instances.
                withRootDiskChoice
                    (if value == "none" then
                        Nothing

                     else
                        Just (NumericTextInput.validate (rootDiskSizeInputParams Nothing Nothing) value |> Tuple.first)
                    )
                    model
      }
    , { key = "network"
      , encode = .networkUuid
      , decode = \_ value model -> { model | networkUuid = nonEmpty value }
      }
    , { key = floatingIpFormFieldKey
      , encode =
            \model ->
                Just
                    (case model.floatingIpCreationOption of
                        Automatic ->
                            "auto"

                        DoNotUseFloatingIp ->
                            "none"

                        UseFloatingIp CreateNewFloatingIp _ ->
                            "new"

                        UseFloatingIp (UseExistingFloatingIp ipUuid) _ ->
                            ipUuid
                    )
      , decode =
            \_ value model ->
                case value of
                    "" ->
                        model

                    "auto" ->
                        { model | floatingIpCreationOption = Automatic }

                    "none" ->
                        { model | floatingIpCreationOption = DoNotUseFloatingIp }

                    "new" ->
                        { model | floatingIpCreationOption = UseFloatingIp CreateNewFloatingIp Unknown }

                    ipUuid ->
                        { model | floatingIpCreationOption = UseFloatingIp (UseExistingFloatingIp ipUuid) Unknown }
      }
    , { key = keypairFormFieldKey
      , encode = .keypairName
      , decode = \_ value model -> { model | keypairName = nonEmpty value, keypairChosen = True }
      }
    , { key = "securitygroup"
      , encode = .securityGroupUuid
      , decode =
            \_ value model ->
                { model
                    | securityGroupUuid = nonEmpty value
                    , securityGroupFromUrl = not (String.isEmpty value)
                }
      }
    , boolFormField "desktop" .deployDesktopEnvironment (\value model -> { model | deployDesktopEnvironment = value })
    , boolFormField "osupdates" .installOperatingSystemUpdates (\value model -> { model | installOperatingSystemUpdates = value })
    , boolFormField "advanced" .showAdvancedOptions (\value model -> { model | showAdvancedOptions = value })
    ]


boolFormField : String -> (Model -> Bool) -> (Bool -> Model -> Model) -> FormFieldCodec
boolFormField key get set =
    { key = key
    , encode =
        \model ->
            Just
                (if get model then
                    "true"

                 else
                    "false"
                )
    , decode =
        \_ value model ->
            case value of
                "true" ->
                    set True model

                "false" ->
                    set False model

                _ ->
                    model
    }


nonEmpty : String -> Maybe String
nonEmpty value =
    if String.isEmpty value then
        Nothing

    else
        Just value


{-| A flavor this form does not offer, or one that no longer exists, falls back to the default.
-}
resolveRequestedFlavor : List OSTypes.Flavor -> OSTypes.FlavorId -> Model -> Model
resolveRequestedFlavor flavors flavorId model =
    { model
        | selectedFlavor =
            getAllowedFlavors model flavors
                |> List.filter (\flavor -> flavor.id == flavorId)
                |> List.head
                |> Maybe.map WithSelectedFlavor
                |> Maybe.withDefault DefaultFlavorSelection
        , requestedFlavorId = Nothing
    }


{-| Record the key the page chooses by default, as the user's keys arrive, and choose it unless the page
URL or the user already chose a key. A key chosen elsewhere, even None, stays, and stays in the URL
because it now differs from the default. A chosen key the user lacks, such as one in a link from
someone else, falls back to the default rather than failing Create.
-}
withDefaultKeypair : Maybe OSTypes.KeypairName -> List OSTypes.KeypairName -> Model -> Model
withDefaultKeypair defaultKeypairName keypairNames model =
    let
        withDefault =
            { model | defaultFormFields = Dict.update keypairFormFieldKey (\_ -> defaultKeypairName) model.defaultFormFields }

        chosenKeypairMissing =
            case model.keypairName of
                Just keypairName ->
                    not (List.member keypairName keypairNames)

                Nothing ->
                    False
    in
    if model.keypairChosen && not chosenKeypairMissing then
        withDefault

    else
        { withDefault | keypairName = defaultKeypairName, keypairChosen = False }


{-| Whether Create can use the key the form holds. Only a link can choose a key before the user's keys
load, and Create waits for them so that a key the user lacks falls back to the default first: Nova looks
a server's `key_name` up among the calling user's keys, and rejects one the user lacks with a 400
`"Invalid key_name provided."` (`objects.KeyPair.get_by_name(context, context.user_id, key_name)` in
nova/compute/api.py, mapped to that error in nova/api/openstack/compute/servers.py), so an unchecked
key would fail only at Create.
-}
type KeypairCheck
    = KeypairReady
    | KeypairAwaitingKeys
      -- The keys failed to load, so the key cannot be checked until the page asks for them again, which
      -- it does only when opened. Create stays blocked until the user chooses no key instead.
    | KeypairUncheckable


keypairCheck : RDPP.RemoteDataPlusPlus error (List OSTypes.Keypair) -> Maybe OSTypes.KeypairName -> KeypairCheck
keypairCheck keypairs keypairName =
    if keypairName == Nothing || RDPP.gotData keypairs then
        KeypairReady

    else if keypairsFailedToLoad keypairs then
        KeypairUncheckable

    else
        KeypairAwaitingKeys


keypairsFailedToLoad : RDPP.RemoteDataPlusPlus error (List OSTypes.Keypair) -> Bool
keypairsFailedToLoad keypairs =
    case ( keypairs.data, keypairs.refreshStatus ) of
        ( RDPP.DontHave, RDPP.NotLoading (Just _) ) ->
            True

        _ ->
            False


{-| Whether the key picker offers its choices despite the user's keys failing to load: once a link or the
user has chosen a key setting, so that None stays on offer as the way past a key Create cannot check.
-}
keypairChoiceWithoutKeys : Project -> Model -> Bool
keypairChoiceWithoutKeys project model =
    model.keypairChosen && keypairsFailedToLoad project.keypairs


withProjectKeypairs : Project -> Model -> Model
withProjectKeypairs project =
    withDefaultKeypair (initialKeypairName project) (project.keypairs |> RDPP.withDefault [] |> List.map .name)


initialKeypairName : Project -> Maybe OSTypes.KeypairName
initialKeypairName project =
    let
        projectKeypairNames : List OSTypes.KeypairName
        projectKeypairNames =
            project.keypairs |> RDPP.withDefault [] |> List.map .name

        keypairNameOfNewestServerCreatedByUser =
            let
                newestServerCreatedByUser : Maybe Server
                newestServerCreatedByUser =
                    let
                        serverSorter : Server -> Int
                        serverSorter s =
                            s.osProps.details.created |> Time.posixToMillis
                    in
                    project.servers
                        |> RDPP.withDefault []
                        |> List.filter
                            (\s ->
                                GetterSetters.serverCreatedByCurrentUser project s.osProps.uuid
                                    |> Maybe.withDefault False
                            )
                        |> List.sortBy serverSorter
                        |> List.head

                maybeKn : Maybe OSTypes.KeypairName
                maybeKn =
                    newestServerCreatedByUser
                        |> Maybe.andThen (\s -> s.osProps.details.keypairName)
            in
            maybeKn
                -- Ensure there is actually a keypair with this name
                -- (i.e. that the user didn't delete it since creating the server)
                |> Maybe.andThen
                    (\kn ->
                        if List.member kn projectKeypairNames then
                            Just kn

                        else
                            Nothing
                    )

        anyKeypairNameBelongingToUser =
            projectKeypairNames
                |> List.head
    in
    -- Use the first of these which resolves to `Just` a keypair name.
    [ keypairNameOfNewestServerCreatedByUser, anyKeypairNameBelongingToUser ]
        |> List.filterMap identity
        |> List.head


getAllowedFlavors : Model -> List OSTypes.Flavor -> List OSTypes.Flavor
getAllowedFlavors model projectFlavors =
    let
        allowedFlavors : List OSTypes.Flavor
        allowedFlavors =
            case model.restrictFlavorIds of
                Nothing ->
                    projectFlavors

                -- An instance type's flavor restriction lists the flavors the user may choose from
                -- (docs/instance-types.md), as the flavor picker shows them.
                Just restrictedFlavorIds ->
                    List.filter (\flavor -> List.member flavor.id restrictedFlavorIds) projectFlavors
    in
    GetterSetters.sortedFlavors allowedFlavors


update : Msg -> SharedModel -> Project -> Model -> ( Model, Cmd Msg, SharedMsg.SharedMsg )
update msg sharedModel project model =
    case msg of
        GotUrlWriteDue urlWrite ->
            if urlWrite == model.urlWrite then
                ( model
                , Route.replaceUrl sharedModel.viewContext <|
                    Route.ProjectRoute (GetterSetters.projectIdentifier project) <|
                        Route.ServerCreate (routeParams model)
                , SharedMsg.NoOp
                )

            else
                ( model, Cmd.none, SharedMsg.NoOp )

        _ ->
            let
                ( formModel, cmd, sharedMsg ) =
                    updateForm msg sharedModel project model

                newModel =
                    forgetChangedLinkCopy model formModel
            in
            if routeParams newModel == routeParams model then
                ( newModel, cmd, sharedMsg )

            else
                let
                    awaitingWrite =
                        { newModel | urlWrite = newModel.urlWrite + 1 }
                in
                ( awaitingWrite
                , Cmd.batch
                    [ cmd
                    , Process.sleep urlWriteDelayMs
                        |> Task.perform (\_ -> GotUrlWriteDue awaitingWrite.urlWrite)
                    ]
                , sharedMsg
                )


{-| How long the form waits for changes to stop before writing them to the page URL. Writing on every
change lets a dragged slider or a held key exceed browsers' rate limits on `history.replaceState`:
WebKit throws a SecurityError past 100 calls in 10 seconds (`perStateObjectTimeSpanLimit` in
WebCore's History.cpp), which stops the Elm runtime running any further commands, and Blink & Gecko
silently drop calls past 200, leaving the URL behind the form. A burst of changes makes one write, so
writes reach the browser at least a delay apart, which keeps even steady editing to 20 in 10 seconds.
-}
urlWriteDelayMs : Float
urlWriteDelayMs =
    500


updateForm : Msg -> SharedModel -> Project -> Model -> ( Model, Cmd Msg, SharedMsg.SharedMsg )
updateForm msg { viewContext } project model =
    case msg of
        GotRandomServerName name ->
            ( { model | randomServerName = name, serverName = name }, Cmd.none, SharedMsg.NoOp )

        GotChooseRandomServerName ->
            let
                generateCmd =
                    RandomHelper.generateServerName
                        (\serverName ->
                            GotRandomServerName serverName
                        )
            in
            ( model, generateCmd, SharedMsg.NoOp )

        GotServerName name ->
            ( { model | serverName = name }, Cmd.none, SharedMsg.NoOp )

        GotCount count ->
            ( enforceQuotaCompliance viewContext project { model | count = count }, Cmd.none, SharedMsg.NoOp )

        GotCreateServerButtonPressed netUuid flavorId ->
            let
                -- An existing floating IP from a link is checked as the project's floating IPs arrive, so one
                -- still unchecked when Create is pressed is treated as one the project does not offer.
                checkedModel =
                    withOfferedFloatingIp (offeredFloatingIpUuids project) { model | createServerAttempted = True }

                requestedModel =
                    { checkedModel | floatingIpCreationOption = floatingIpOptionForNetwork project netUuid checkedModel.floatingIpCreationOption }
            in
            ( checkedModel
            , Cmd.none
            , SharedMsg.ProjectMsg (GetterSetters.projectIdentifier project) (SharedMsg.RequestCreateServer requestedModel netUuid flavorId)
            )

        GotFlavorId flavorId ->
            case GetterSetters.flavorLookup project flavorId of
                Nothing ->
                    -- Should we indicate an error here? How?
                    ( model, Cmd.none, SharedMsg.NoOp )

                Just flavor ->
                    ( { model | selectedFlavor = WithSelectedFlavor flavor }
                        |> withRootDiskDefault project
                        |> enforceQuotaCompliance viewContext project
                    , Cmd.none
                    , SharedMsg.NoOp
                    )

        GotVolSizeTextInput maybeVolSizeInput ->
            ( enforceQuotaCompliance viewContext project (withRootDiskChoice maybeVolSizeInput model), Cmd.none, SharedMsg.NoOp )

        GotUserDataTemplate userData ->
            ( { model | userDataTemplate = userData }, Cmd.none, SharedMsg.NoOp )

        GotNetworks ->
            -- SharedModel just updated with new networks, choose a default if haven't done so already
            if model.networkUuid == Nothing then
                case Helpers.newServerNetworkOptions project of
                    AutoSelectedNetwork netUuid ->
                        ( withFormDefault "network" { model | networkUuid = Just netUuid }, Cmd.none, SharedMsg.NoOp )

                    _ ->
                        ( model, Cmd.none, SharedMsg.NoOp )

            else
                ( model, Cmd.none, SharedMsg.NoOp )

        GotFlavorsImagesOrVolumeQuota ->
            -- SharedModel just updated with new flavors, images or volume quota, so a flavor the page URL asked for
            -- can be found, and the root disk default, which depends on all three, can be chosen.
            let
                withRequestedFlavor =
                    case ( model.requestedFlavorId, RDPP.toMaybe project.flavors ) of
                        ( Just flavorId, Just flavors ) ->
                            resolveRequestedFlavor flavors flavorId model

                        _ ->
                            model
            in
            ( withRootDiskDefault project withRequestedFlavor, Cmd.none, SharedMsg.NoOp )

        GotNetworkUuid maybeNetworkUuid ->
            ( { model | networkUuid = maybeNetworkUuid }, Cmd.none, SharedMsg.NoOp )

        GotAutoAllocatedNetwork autoAllocatedNetworkUuid ->
            if model.networkUuid == Nothing then
                ( withFormDefault "network" { model | networkUuid = Just autoAllocatedNetworkUuid }, Cmd.none, SharedMsg.NoOp )

            else
                ( model, Cmd.none, SharedMsg.NoOp )

        GotShowAdvancedOptions showAdvancedOptions ->
            ( { model | showAdvancedOptions = showAdvancedOptions }, Cmd.none, SharedMsg.NoOp )

        GotKeypairName maybeKeypairName ->
            -- Drop the upload confirmation, which says the uploaded key is the one chosen
            ( { model | keypairName = maybeKeypairName, keypairChosen = True, uploadedKeypairName = Nothing }, Cmd.none, SharedMsg.NoOp )

        GotKeypairs ->
            -- SharedModel just updated with new keys, so the page can choose the default key it could not choose
            -- if it opened before they loaded.
            ( withProjectKeypairs project model, Cmd.none, SharedMsg.NoOp )

        GotSecurityGroupUuid maybeSecurityGroupUuid ->
            ( { model | securityGroupUuid = maybeSecurityGroupUuid }, Cmd.none, SharedMsg.NoOp )

        GotSecurityGroups securityGroups ->
            ( withProjectSecurityGroups viewContext project securityGroups model, Cmd.none, SharedMsg.NoOp )

        GotDeployGuacamole maybeDeployGuacamole ->
            ( { model | deployGuacamole = maybeDeployGuacamole }, Cmd.none, SharedMsg.NoOp )

        GotDeployDesktopEnvironment deployDesktopEnvironment ->
            ( { model | deployDesktopEnvironment = deployDesktopEnvironment }, Cmd.none, SharedMsg.NoOp )

        GotInstallOperatingSystemUpdates installUpdates ->
            ( { model | installOperatingSystemUpdates = installUpdates }, Cmd.none, SharedMsg.NoOp )

        GotFloatingIps ->
            -- Any project's floating IPs arriving sends this, so this project's may not have loaded yet.
            if RDPP.gotData project.floatingIps then
                ( withOfferedFloatingIp (offeredFloatingIpUuids project) model, Cmd.none, SharedMsg.NoOp )

            else
                ( model, Cmd.none, SharedMsg.NoOp )

        GotFloatingIpCreationOption floatingIpOption ->
            ( { model | floatingIpCreationOption = floatingIpOption }, Cmd.none, SharedMsg.NoOp )

        GotInjectOpenStackCredentials injectOpenStackCredentials ->
            ( { model | injectOpenStackCredentials = injectOpenStackCredentials }, Cmd.none, SharedMsg.NoOp )

        GotIncludeWorkflow includeWorkflow ->
            ( { model
                | includeWorkflow = includeWorkflow
                , workflowInputIsValid =
                    if includeWorkflow then
                        Just False

                    else
                        Nothing
                , workflowInputRepository = ""
                , workflowInputReference = ""
                , workflowInputPath = ""
              }
            , Cmd.none
            , SharedMsg.NoOp
            )

        GotWorkflowRepository repository ->
            let
                newWorkflowInputIsValid =
                    if model.workflowInputIsValid /= Nothing then
                        Just
                            (workflowInputIsValid
                                ( model.workflowInputRepository
                                , model.workflowInputReference
                                , model.workflowInputPath
                                )
                            )

                    else
                        Nothing
            in
            ( { model
                | workflowInputRepository = repository
                , workflowInputIsValid = newWorkflowInputIsValid
              }
            , Cmd.none
            , SharedMsg.NoOp
            )

        GotWorkflowInputLoseFocus ->
            ( { model
                | workflowInputIsValid =
                    Just
                        (workflowInputIsValid
                            ( model.workflowInputRepository
                            , model.workflowInputReference
                            , model.workflowInputPath
                            )
                        )
              }
            , Cmd.none
            , SharedMsg.NoOp
            )

        GotWorkflowReference reference ->
            ( { model
                | workflowInputReference = reference
              }
            , Cmd.none
            , SharedMsg.NoOp
            )

        GotWorkflowPath path ->
            ( { model
                | workflowInputPath = path
              }
            , Cmd.none
            , SharedMsg.NoOp
            )

        SharedMsg sharedMsg ->
            ( model, Cmd.none, sharedMsg )

        GotUrlWriteDue _ ->
            -- Handled by `update`, which owns the page URL.
            ( model, Cmd.none, SharedMsg.NoOp )

        GotCopyLinkPressed ->
            -- Forgetting the last outcome lets the note appear afresh, so a repeat copy can be announced
            -- again; when the result lands in the same animation frame, Elm draws no change at all.
            ( { model | linkCopy = Nothing }, Ports.copyLink (shareLink viewContext project model), SharedMsg.NoOp )

        GotLinkCopy linkCopy ->
            ( withLinkCopy (shareLink viewContext project model) linkCopy model, Cmd.none, SharedMsg.NoOp )

        NoOp ->
            ( model, Cmd.none, SharedMsg.NoOp )


getSelectedFlavorMaybe : Model -> RDPP.RemoteDataPlusPlus HttpErrorWithBody (List OSTypes.Flavor) -> Maybe OSTypes.Flavor
getSelectedFlavorMaybe model projectFlavors =
    case projectFlavors.data of
        RDPP.DontHave ->
            Nothing

        RDPP.DoHave flavors _ ->
            case getAllowedFlavors model flavors of
                [] ->
                    Nothing

                smallestFlavor :: _ ->
                    Just <| getSelectedFlavor model.selectedFlavor smallestFlavor


getSelectedFlavor : SelectedFlavor -> OSTypes.Flavor -> OSTypes.Flavor
getSelectedFlavor flavorSelection smallestFlavor =
    case flavorSelection of
        WithSelectedFlavor flavor ->
            flavor

        DefaultFlavorSelection ->
            smallestFlavor


{-| Bound the requested count by every limit that applies to the current selection.

  - A count of one is always left since we cannot ask the form to create zero of something.
  - The form does block us from trying to create 1 we cannot afford.

-}
enforceQuotaCompliance : View.Types.Context -> Project -> Model -> Model
enforceQuotaCompliance context project model =
    case
        ( getSelectedFlavorMaybe model project.flavors
        , project.computeQuota.data
        , project.volumeQuota.data
        )
    of
        ( Just flavor, RDPP.DoHave computeQuota _, RDPP.DoHave volumeQuota _ ) ->
            let
                availServers =
                    capacitiesFor context project model flavor computeQuota volumeQuota
                        |> FlavorLimits.maxCount
            in
            { model
                | count =
                    case availServers of
                        Just availServers_ ->
                            min model.count (max 1 availServers_)

                        Nothing ->
                            model.count
            }

        ( _, _, _ ) ->
            model


{-| What every applicable limit permits, given the current selection.
-}
capacitiesFor : View.Types.Context -> Project -> Model -> OSTypes.Flavor -> OSTypes.ComputeQuota -> OSTypes.VolumeQuota -> List FlavorLimits.ResourceCapacity
capacitiesFor context project model flavor computeQuota volumeQuota =
    FlavorLimits.capacities
        { computeQuota = computeQuota
        , customResources = GetterSetters.getCustomResources project context
        , flavor = flavor
        , registeredLimits = RDPP.toMaybe project.registeredLimits
        , projectLimits = RDPP.toMaybe project.projectLimits
        , projectUsages = RDPP.toMaybe project.projectUsages
        , volumeBackedGb =
            model.volSizeTextInput
                |> Maybe.andThen NumericTextInput.toMaybe
        , volumeQuota = volumeQuota
        }


{-| The most instances the form offers to create at once. A historical cap (2022) for browser
responsiveness: creating many at a time made Exosphere slow and unresponsive.

TODO: Revisit this cap, which rests on a performance assumption. Measure where the browser actually
slows down, or create a batch in one request with Nova's multi-create (`min_count` / `max_count`)
instead of one request per instance.

-}
countAvailPerApp : Int
countAvailPerApp =
    25


{-| The most instances the current selection lets the form create at once. A count above it, asked
for by the page URL or left behind when limits load or tighten, blocks Create instead of being lowered,
so the URL keeps asking for what it asked for.
-}
maxCreatableCount : View.Types.Context -> Project -> Model -> OSTypes.Flavor -> OSTypes.ComputeQuota -> OSTypes.VolumeQuota -> Int
maxCreatableCount context project model flavor computeQuota volumeQuota =
    capacitiesFor context project model flavor computeQuota volumeQuota
        |> FlavorLimits.maxCount
        |> Maybe.map (min countAvailPerApp)
        |> Maybe.withDefault countAvailPerApp


{-| Until the user or the page URL chooses a root disk option, choose it for them, and record it as the
field's default so the page's own choice stays out of the URL.

Nova's default policy refuses image-backed servers on flavors with no root disk, so these get a custom disk size large enough for the image, within the volume capacity left. Other flavors, and zero-disk flavors when no size fits, get the image default.

-}
withRootDiskDefault : Project -> Model -> Model
withRootDiskDefault project model =
    if model.rootDiskChosen then
        model

    else
        withFormDefault volumeFormFieldKey
            { model
                | volSizeTextInput =
                    case ( getSelectedFlavorMaybe model project.flavors, RDPP.toMaybe project.volumeQuota ) of
                        ( Just flavor, Just volumeQuota ) ->
                            if flavor.disk_root == 0 && canLaunchVolBacked (max 2 (minimumImageSizeGb project model.imageUuid |> Maybe.withDefault 0)) volumeQuota then
                                Just <| ValidNumericTextInput (customDiskSizeDefaultGb project model volumeQuota)

                            else
                                Nothing

                        _ ->
                            Nothing
            }


{-| Take a root disk option that the user or the page URL chose. The page URL keeps it even when it matches the
size the form would choose, since that size moves with the image and the volume quota left, so a link without it
could open with a different size.
-}
withRootDiskChoice : Maybe NumericTextInput -> Model -> Model
withRootDiskChoice volSizeTextInput model =
    { model
        | volSizeTextInput = volSizeTextInput
        , rootDiskChosen = True
        , defaultFormFields = Dict.remove volumeFormFieldKey model.defaultFormFields
    }


view : View.Types.Context -> Project -> Time.Posix -> Model -> Element.Element Msg
view context project currentTime model =
    let
        maybeImage =
            GetterSetters.imageLookup project model.imageUuid

        serverNameExists =
            Validation.serverNameExists project model.serverName

        invalidNameReasons =
            serverNameValidator (Just context.localization.virtualComputer) model.serverName

        serverNameValidationStatusAttributes =
            case ( invalidNameReasons, serverNameExists ) of
                ( Nothing, False ) ->
                    VH.validInputAttributes context.palette

                ( Nothing, True ) ->
                    VH.warningInputAttributes context.palette

                ( Just _, _ ) ->
                    VH.invalidInputAttributes context.palette

        renderInvalidNameReasons =
            case invalidNameReasons of
                Just reasons ->
                    List.map (invalidMessage context.palette) reasons

                Nothing ->
                    []

        createAwaitsNetworks =
            awaitingNetworks project.networks model.networkUuid

        networksLoadingGuidance =
            "Loading networks, please wait a moment."

        maybeNetworkGuidance =
            case Helpers.newServerNetworkOptions project of
                NetworksLoading ->
                    Just networksLoadingGuidance

                AutoSelectedNetwork _ ->
                    -- The network list may still be loading after the auto-allocated network arrives, and Create
                    -- waits for it while the form holds a network
                    if createAwaitsNetworks then
                        Just networksLoadingGuidance

                    else
                        Nothing

                ManualNetworkSelection ->
                    case model.networkUuid of
                        Just _ ->
                            Nothing

                        Nothing ->
                            Just <|
                                String.join " "
                                    [ "Exosphere could not determine a suitable network to create a server."
                                    , "Please select a network in the advanced options."
                                    ]

                NoneAvailable ->
                    Just <|
                        String.join " "
                            [ "No networks to create a server available."
                            , "Please contact your " ++ context.localization.openstackWithOwnKeystone ++ " administrator."
                            ]

        renderNetworkGuidance =
            case maybeNetworkGuidance of
                Nothing ->
                    Element.none

                Just guidanceText ->
                    Element.paragraph
                        [ Font.color (SH.toElementColor context.palette.danger.textOnNeutralBG)
                        , Element.alignRight
                        ]
                        [ Element.text guidanceText
                        ]

        contents : OSTypes.Flavor -> OSTypes.ComputeQuota -> OSTypes.VolumeQuota -> List (Element.Element Msg)
        contents flavor computeQuota volumeQuota =
            let
                canBeLaunched quota fl =
                    OSQuotas.computeQuotaFlavorAvailServers quota fl
                        |> Maybe.map (\count -> count >= 1)
                        |> Maybe.withDefault False

                flavors =
                    RDPP.withDefault [] project.flavors

                flavorsToShow =
                    model.restrictFlavorIds
                        |> Maybe.map (List.filterMap (GetterSetters.flavorLookup project))
                        |> Maybe.withDefault flavors

                flavorLimitEvaluation =
                    FlavorLimits.evaluate
                        { computeQuota = computeQuota
                        , computeQuotaOperation = FlavorLimits.Create
                        , customResources = GetterSetters.getCustomResources project context
                        , flavors = flavorsToShow
                        , locale = context.locale
                        , localization = context.localization
                        , registeredLimits = RDPP.toMaybe project.registeredLimits
                        , projectLimits = RDPP.toMaybe project.projectLimits
                        , projectUsages = RDPP.toMaybe project.projectUsages
                        }

                selectedFlavorExceedsLimits =
                    FlavorLimits.exceedsLimit flavor.id flavorLimitEvaluation

                flavorAvailability : List Bool
                flavorAvailability =
                    flavorsToShow
                        |> List.map (canBeLaunched computeQuota)

                hasAvailableResources =
                    List.any identity flavorAvailability

                countExceedsLimits =
                    model.count > maxCreatableCount context project model flavor computeQuota volumeQuota

                invalidVolSizeTextInput =
                    case model.volSizeTextInput of
                        Just (InvalidNumericTextInput _) ->
                            True

                        _ ->
                            False

                invalidWorkflowTextInput =
                    model.workflowInputRepository == "" && model.workflowInputIsValid == Just False

                invalidInputs =
                    invalidVolSizeTextInput
                        || invalidWorkflowTextInput
                        || (keypairCheckResult /= KeypairReady)
                        || selectedFlavorExceedsLimits
                        || countExceedsLimits
                        || not hasAvailableResources
                        || (compareDiskSize project model |> Helpers.ValidationResult.isInvalid)

                ( createOnPress, maybeInvalidFormFields ) =
                    case ( invalidNameReasons, invalidInputs ) of
                        ( Nothing, False ) ->
                            case model.networkUuid of
                                Just netUuid ->
                                    if createAwaitsNetworks then
                                        -- The network guidance says the networks are loading
                                        ( Nothing, Nothing )

                                    else
                                        ( Just <| GotCreateServerButtonPressed netUuid flavor.id
                                        , Nothing
                                        )

                                _ ->
                                    let
                                        invalidNetworkField =
                                            if model.networkUuid == Nothing then
                                                [ "network" ]

                                            else
                                                []

                                        invalidFormFields =
                                            invalidNetworkField
                                    in
                                    ( Nothing, Just invalidFormFields )

                        ( _, _ ) ->
                            let
                                invalidNameFormField =
                                    if invalidNameReasons == Nothing then
                                        []

                                    else
                                        [ context.localization.virtualComputer ++ " name" ]

                                invalidVolSizeField =
                                    if invalidVolSizeTextInput then
                                        [ "custom root disk size" ]

                                    else
                                        []

                                invalidWorkflowField =
                                    if invalidWorkflowTextInput then
                                        [ "workflow repository" ]

                                    else
                                        []

                                invalidFlavorField =
                                    if selectedFlavorExceedsLimits then
                                        [ context.localization.virtualComputerHardwareConfig ]

                                    else
                                        []

                                invalidCountField =
                                    if countExceedsLimits then
                                        [ context.localization.virtualComputer ++ " count" ]

                                    else
                                        []

                                invalidFormFields =
                                    invalidNameFormField
                                        ++ invalidVolSizeField
                                        ++ invalidWorkflowField
                                        ++ invalidFlavorField
                                        ++ invalidCountField
                            in
                            ( Nothing, Just invalidFormFields )

                createButton =
                    if model.createServerAttempted then
                        loading
                            ("Creating "
                                ++ context.localization.virtualComputer
                                |> Helpers.String.toTitleCase
                            )

                    else
                        Button.primary
                            context.palette
                            { text = "Create"
                            , onPress = createOnPress
                            }

                invalidFormHintView =
                    if hasAvailableResources == False then
                        -- this error isn't form field specific, show it over other errors
                        let
                            invalidFormHint =
                                String.join " "
                                    [ context.localization.maxResourcesPerProject
                                        |> Helpers.String.pluralize
                                        |> Helpers.String.toTitleCase
                                    , "have been exhausted. Contact your"
                                    , context.localization.openstackWithOwnKeystone
                                    , "administrator, or delete some stuff"
                                    ]
                        in
                        invalidMessage context.palette invalidFormHint

                    else if selectedFlavorExceedsLimits then
                        invalidMessage context.palette <|
                            FlavorLimits.invalidSelectionMessage context.localization

                    else if keypairCheckResult == KeypairAwaitingKeys then
                        Text.body <|
                            String.join " "
                                [ "Loading your"
                                , Helpers.String.pluralize context.localization.pkiPublicKeyForSsh
                                , "to check the one this link chose"
                                ]

                    else if keypairCheckResult == KeypairUncheckable then
                        warningMessage context.palette <|
                            String.join " "
                                [ "Could not load your"
                                , Helpers.String.pluralize context.localization.pkiPublicKeyForSsh
                                , "to check the one this link chose. Choose None to create without one, or reload the page to try again."
                                ]

                    else
                        case maybeInvalidFormFields of
                            Nothing ->
                                Element.none

                            Just _ ->
                                let
                                    genericInvalidFormHint =
                                        "Please correct problems with the form"

                                    invalidFormHint =
                                        case maybeInvalidFormFields of
                                            Just invalidFormFields ->
                                                if List.isEmpty invalidFormFields then
                                                    genericInvalidFormHint

                                                else
                                                    let
                                                        invalidFormFieldsString =
                                                            Helpers.String.itemsListToString <|
                                                                List.map (\s -> "'" ++ s ++ "'")
                                                                    invalidFormFields
                                                    in
                                                    if List.length invalidFormFields == 1 then
                                                        "Please correct problem with "
                                                            ++ invalidFormFieldsString
                                                            ++ " field"

                                                    else
                                                        "Please correct problems with "
                                                            ++ invalidFormFieldsString
                                                            ++ " fields"

                                            Nothing ->
                                                genericInvalidFormHint
                                in
                                invalidMessage context.palette invalidFormHint

                hasAnyKeypairs : Bool
                hasAnyKeypairs =
                    project.keypairs |> RDPP.withDefault [] |> List.isEmpty |> not

                keypairCheckResult : KeypairCheck
                keypairCheckResult =
                    keypairCheck project.keypairs model.keypairName

                -- Keep the picker outside Advanced Options while Create waits on a link's key, and after keys that
                -- failed to load, so None, the way past them, stays in view once chosen.
                keypairPickerUpFront : Bool
                keypairPickerUpFront =
                    hasAnyKeypairs || keypairCheckResult /= KeypairReady || keypairChoiceWithoutKeys project model

                maybeOperatingSystem =
                    maybeImage |> Maybe.andThen detectImageOperatingSystem
            in
            [ Element.column
                [ Element.spacing spacer.px8
                , Element.width Element.fill
                ]
                (Element.row
                    [ Element.spacing spacer.px8
                    , Element.width Element.fill
                    ]
                    [ Input.text
                        (VH.inputItemAttributes context.palette
                            ++ serverNameValidationStatusAttributes
                        )
                        { text = model.serverName
                        , placeholder =
                            Just
                                (Input.placeholder
                                    []
                                    (Element.text <|
                                        String.join " "
                                            [ "Example, My"
                                            , context.localization.virtualComputer
                                                |> Helpers.String.toTitleCase
                                            ]
                                    )
                                )
                        , onChange = GotServerName
                        , label =
                            Input.labelLeft []
                                (VH.requiredLabel context.palette (Element.text "Name"))
                        }
                    , Button.default
                        context.palette
                        { text = "Random Name"
                        , onPress = Just GotChooseRandomServerName
                        }
                    ]
                    :: renderInvalidNameReasons
                    ++ Forms.resourceNameAlreadyExists context project currentTime { resource = Compute model.serverName, onSuggestionPressed = \suggestion -> GotServerName suggestion, errorLevel = Warning }
                )
            , Element.row [ Element.spacing spacer.px8 ]
                [ Text.strong <|
                    String.concat
                        [ context.localization.staticRepresentationOfBlockDeviceContents
                            |> Helpers.String.toTitleCase
                        , ": "
                        ]
                , Element.text model.imageName
                , case
                    maybeOperatingSystem
                        |> Maybe.map (\{ supported, distribution } -> ( supported, distribution ))
                  of
                    Just ( Just False, distribution ) ->
                        Element.row
                            [ Element.spacing spacer.px8
                            , Font.color (SH.toElementColor context.palette.danger.textOnNeutralBG)
                            , Element.htmlAttribute <|
                                Html.Attributes.title <|
                                    String.join " "
                                        [ "You can still use this"
                                        , context.localization.staticRepresentationOfBlockDeviceContents
                                        , "but it may not work with some features of Exosphere"
                                        ]
                            ]
                            [ Icon.featherIcon [] Icons.alertCircle
                            , Element.text
                                (String.join " "
                                    [ "Exosphere does not support launching"
                                    , distribution
                                    , Helpers.String.pluralize context.localization.virtualComputer
                                    ]
                                )
                            ]

                    Just ( Just True, distribution ) ->
                        Element.row
                            [ Element.spacing spacer.px8
                            , Font.color (SH.toElementColor context.palette.success.textOnNeutralBG)
                            ]
                            [ Icon.featherIcon [] Icons.checkCircle
                            , Element.text (distribution ++ " is officially supported by Exosphere")
                            ]

                    _ ->
                        Element.none
                ]
            , Page.QuotaUsage.view context Page.QuotaUsage.Full (Page.QuotaUsage.Compute project)
            , VH.flavorPicker context
                project
                model.restrictFlavorIds
                Nothing
                flavorLimitEvaluation
                (\flavorGroupTipId -> SharedMsg <| SharedMsg.TogglePopover flavorGroupTipId)
                (Helpers.String.hyphenate [ "serverCreateFlavorGroupTip", project.auth.project.uuid ])
                Nothing
                (Just flavor.id)
                GotFlavorId
            , volBackedPrompt project context model volumeQuota flavor
            , countPicker context project model computeQuota volumeQuota flavor
            , desktopEnvironmentPicker context project model
            , customWorkflowInput context project model
            , if keypairPickerUpFront then
                keypairPicker context project model

              else
                -- No keypairs, so show this further down in advanced options
                Element.none
            , -- A group a link chose shows even without experimental features, rather than applying out of sight.
              if context.experimentalFeaturesEnabled || model.securityGroupFromUrl then
                securityGroupPicker context project model

              else
                Element.none
            , Element.column
                [ Element.spacing spacer.px32 ]
              <|
                Input.radioRow [ Element.spacing spacer.px32 ]
                    { label =
                        Input.labelAbove VH.radioLabelAttributes
                            (Text.strong "Advanced Options")
                    , onChange = GotShowAdvancedOptions
                    , options =
                        [ Input.option False (Element.text "Hide")
                        , Input.option True (Element.text "Show")

                        {- -}
                        ]
                    , selected = Just model.showAdvancedOptions
                    }
                    :: (if not model.showAdvancedOptions then
                            [ Element.none ]

                        else
                            [ skipOperatingSystemUpdatesPicker context model
                            , guacamolePicker context model
                            , networkPicker context project model
                            , floatingIpPicker context project model
                            , openStackCredentialInjectionInput context project model
                            , if keypairPickerUpFront then
                                -- Show this further up, outside of the advanced options
                                Element.none

                              else
                                keypairPicker context project model
                            , userDataInput context model
                            ]
                       )
            , externalNetworkNotice context project model
            , renderNetworkGuidance
            , securityGroupCollisionWarning context project
            , projectDefaultSecurityGroupNote context project model
            , Element.row
                [ -- add extra padding to make it look separate from all form fields with uniform 32px spacing
                  -- inspired from PF demos: https://www.patternfly.org/v4/components/form/#basic
                  Element.paddingEach { edges | top = spacer.px32 }
                , Element.spacing spacer.px8
                , Element.width Element.fill
                ]
                [ Element.el [ Element.width Element.fill ] invalidFormHintView
                , if model.createServerAttempted then
                    Element.none

                  else
                    Element.el [ Element.alignRight ] <|
                        Button.default context.palette
                            { text = "Copy form link"
                            , onPress = Just GotCopyLinkPressed
                            }
                , Element.el [ Element.alignRight ] createButton
                ]
            , Element.column [ Element.spacing spacer.px8, Element.width Element.fill ] <|
                -- Assistive technologies announce only changes to a live region they already know of, so
                -- it stays in place while empty (MDN, ARIA live regions: "Establish the live region before
                -- updating its content"). The link for copying by hand sits outside it, so a screen
                -- reader announces the outcome without reading out the whole link.
                Element.el [ Region.announce, Element.width Element.fill ]
                    (model.linkCopy |> Maybe.map (linkCopyNote context model) |> Maybe.withDefault Element.none)
                    :: (case model.linkCopy of
                            Just linkCopy ->
                                if linkCopy.copied then
                                    []

                                else
                                    [ linkToCopyByHand context linkCopy ]

                            Nothing ->
                                []
                       )
            ]

        loading message =
            Element.row [ Element.spacing spacer.px16 ]
                [ Spinner.medium context.palette
                , Element.text message
                ]
    in
    Element.column VH.formContainer <|
        [ Text.heading context.palette
            []
            Element.none
            (String.join " "
                [ "Create"
                , context.localization.virtualComputer
                    |> Helpers.String.toTitleCase
                ]
            )
        , uploadedKeypairNotice context model
        , Element.column
            [ -- Keeps form fields from displaying too wide
              Element.width (Element.maximum 600 Element.fill)

            -- PatternFly guidelines: There should be atleast 24 pixels between field inside a form (spacing)
            , Element.spacing spacer.px32
            ]
          <|
            case ( project.flavors.data, project.flavors.refreshStatus ) of
                ( RDPP.DontHave, RDPP.NotLoading Nothing ) ->
                    --
                    [ Element.text "Uninitialized" ]

                ( RDPP.DontHave, RDPP.Loading ) ->
                    [ loading "Loading..." ]

                ( RDPP.DontHave, RDPP.NotLoading (Just _) ) ->
                    -- Error will be shown to the user via another method
                    []

                ( RDPP.DoHave flavors _, _ ) ->
                    let
                        allowedFlavors =
                            getAllowedFlavors model flavors
                    in
                    case allowedFlavors of
                        [] ->
                            case flavors of
                                [] ->
                                    [ Element.text <|
                                        String.concat
                                            [ Helpers.String.toTitleCase context.localization.unitOfTenancy
                                            , " has no flavors assigned. You cannot create "
                                            , Helpers.String.pluralize context.localization.virtualComputer
                                            , " until flavors are made available. Contact your OpenStack administrator."
                                            ]
                                    ]

                                _ ->
                                    [ Element.text <|
                                        String.concat
                                            [ "You are not allowed to use any of the flavors in your "
                                            , context.localization.unitOfTenancy
                                            , ". You cannot create "
                                            , Helpers.String.pluralize context.localization.virtualComputer
                                            , " until flavors are made available. Contact your OpenStack administrator."
                                            ]
                                    ]

                        smallestFlavor :: _ ->
                            case
                                ( RDPP.toMaybe project.computeQuota
                                , RDPP.toMaybe project.volumeQuota
                                )
                            of
                                ( Just computeQuota, Just volumeQuota ) ->
                                    let
                                        selectedFlavor =
                                            getSelectedFlavor model.selectedFlavor smallestFlavor
                                    in
                                    contents selectedFlavor computeQuota volumeQuota

                                _ ->
                                    [ loading "Loading..." ]
        ]


defaultVolSizeGB : Int
defaultVolSizeGB =
    10


{-| The custom disk size the form suggests: large enough for the image, within the volume capacity left.
-}
customDiskSizeDefaultGb : Project -> Model -> OSTypes.VolumeQuota -> Int
customDiskSizeDefaultGb project model volumeQuota =
    let
        sizeGb =
            max defaultVolSizeGB (minimumImageSizeGb project model.imageUuid |> Maybe.withDefault 0)
    in
    case OSQuotas.volumeQuotaAvail volumeQuota |> Tuple.second of
        OSTypes.Limit sizeGbAvail ->
            min sizeGbAvail sizeGb

        OSTypes.Unlimited ->
            sizeGb


{-| The root disk size box, given the most GB the volume quota leaves and the size to suggest.
-}
rootDiskSizeInputParams : Maybe Int -> Maybe Int -> NumericTextInputParams
rootDiskSizeInputParams maxVal defaultVal =
    { labelText = "Root disk size (GB)"
    , minVal = Just 2
    , maxVal = maxVal
    , defaultVal = defaultVal
    , required = True
    }


{-| Whether the volume quota leaves room for a volume-backed root disk of at least the given size in GB.
-}
canLaunchVolBacked : Int -> OSTypes.VolumeQuota -> Bool
canLaunchVolBacked minimumSizeGb volumeQuota =
    let
        ( volumeCountAvail, volumeSizeGbAvail ) =
            OSQuotas.volumeQuotaAvail volumeQuota

        canLaunchVolBackedCount =
            case volumeCountAvail of
                OSTypes.Limit l ->
                    l >= 1

                OSTypes.Unlimited ->
                    True

        canLaunchVolBackedSizeGb =
            case volumeSizeGbAvail of
                OSTypes.Limit l ->
                    l >= minimumSizeGb

                OSTypes.Unlimited ->
                    True
    in
    canLaunchVolBackedCount && canLaunchVolBackedSizeGb


volBackedPrompt : Project -> View.Types.Context -> Model -> OSTypes.VolumeQuota -> OSTypes.Flavor -> Element.Element Msg
volBackedPrompt project context model volumeQuota flavor =
    Element.column [ Element.spacing spacer.px12 ]
        [ Text.strong "Choose a root disk size"
        , -- The size box's own minimum. A size too small for the image is left to `compareDiskSize` to report.
          if canLaunchVolBacked 2 volumeQuota then
            let
                flavorRootDiskSize =
                    flavor.disk_root

                nonVolBackedOptionText =
                    if flavorRootDiskSize == 0 then
                        String.join " "
                            [ "Default for selected"
                            , context.localization.staticRepresentationOfBlockDeviceContents
                            , "(warning, could be too small for your work)"
                            ]

                    else
                        let
                            { locale } =
                                context
                        in
                        String.concat
                            [ FormatNumber.format { locale | decimals = Exact 0 } (toFloat flavorRootDiskSize)
                            , " GB (default for selected "
                            , context.localization.virtualComputerHardwareConfig
                            , ")"
                            ]
            in
            Input.radio [ Element.spacing spacer.px4 ]
                { label = Input.labelHidden "Root disk size"
                , onChange =
                    \new ->
                        let
                            newVolSizeTextInput =
                                if new then
                                    Just <| ValidNumericTextInput (customDiskSizeDefaultGb project model volumeQuota)

                                else
                                    Nothing
                        in
                        GotVolSizeTextInput newVolSizeTextInput
                , options =
                    [ Input.option False (Element.text nonVolBackedOptionText)
                    , Input.option True
                        (Element.text <|
                            String.concat
                                [ "Custom disk size ("
                                , context.localization.blockDevice
                                , "-backed)"
                                ]
                        )
                    ]
                , selected =
                    case model.volSizeTextInput of
                        Just _ ->
                            Just True

                        Nothing ->
                            Just False
                }

          else
            Element.text <|
                String.concat
                    [ "(N/A: "
                    , context.localization.blockDevice
                    , " "
                    , context.localization.maxResourcesPerProject
                    , " exhausted, cannot launch "
                    , Helpers.String.indefiniteArticle context.localization.blockDevice ++ " "
                    , context.localization.blockDevice
                    , "-backed "
                    , context.localization.virtualComputer
                    , ")"
                    ]
        , case model.volSizeTextInput of
            Nothing ->
                Element.none

            Just volSizeTextInput ->
                let
                    ( _, volumeSizeGbAvail ) =
                        OSQuotas.volumeQuotaAvail volumeQuota

                    defaultVolNumericInputParams =
                        rootDiskSizeInputParams
                            (case volumeSizeGbAvail of
                                OSTypes.Limit l ->
                                    Just l

                                OSTypes.Unlimited ->
                                    Nothing
                            )
                            (Just defaultVolSizeGB)
                in
                Element.row [ Element.spacing spacer.px8 ]
                    [ numericTextInput
                        context.palette
                        (VH.inputItemAttributes context.palette)
                        volSizeTextInput
                        defaultVolNumericInputParams
                        (\newInput -> GotVolSizeTextInput <| Just newInput)
                    , case ( volumeSizeGbAvail, volSizeTextInput ) of
                        ( OSTypes.Limit volumeSizeAvail_, ValidNumericTextInput i ) ->
                            if i == volumeSizeAvail_ then
                                Element.text ("(" ++ context.localization.maxResourcesPerProject ++ " max)")

                            else
                                Element.none

                        ( _, _ ) ->
                            Element.none
                    ]
        , case compareDiskSize project model of
            Helpers.ValidationResult.Rejected { actual, acceptable } ->
                "Root disk size of %serverDiskSize% GB is not enough for %imageName%, minimum disk size required is %minDiskSize% GB"
                    |> String.replace "%serverDiskSize%" (actual |> String.fromInt)
                    |> String.replace "%minDiskSize%" (acceptable |> String.fromInt)
                    |> String.replace "%imageName%" model.imageName
                    |> invalidMessage context.palette

            Helpers.ValidationResult.Accepted ->
                Element.none

            Helpers.ValidationResult.Unknown ->
                Element.none
        ]


countPicker :
    View.Types.Context
    -> Project
    -> Model
    -> OSTypes.ComputeQuota
    -> OSTypes.VolumeQuota
    -> OSTypes.Flavor
    -> Element.Element Msg
countPicker context project model computeQuota volumeQuota flavor =
    let
        { locale } =
            context

        limits =
            capacitiesFor context project model flavor computeQuota volumeQuota

        countAvailPerQuota =
            FlavorLimits.maxCount limits

        maxCount =
            maxCreatableCount context project model flavor computeQuota volumeQuota
    in
    Element.column [ Element.spacing spacer.px12 ]
        [ Element.row [ Element.spacing spacer.px12 ]
            [ Text.strong <|
                String.concat
                    [ "How many "
                    , context.localization.virtualComputer
                        |> Helpers.String.pluralize
                        |> Helpers.String.toTitleCase
                    , "?"
                    ]
            , Style.Widgets.ToggleTip.toggleTip
                context
                (\multipleInstancesNamingTipId -> SharedMsg <| SharedMsg.TogglePopover multipleInstancesNamingTipId)
                "multipleInstancesNamingToggleTip"
                (Element.paragraph
                    [ Element.width (Element.fill |> Element.minimum 300)
                    , Element.spacing spacer.px8
                    , Font.regular
                    ]
                    [ Element.text <|
                        String.concat
                            [ "If more than one "
                                ++ context.localization.virtualComputer
                            , " is chosen, each will be named, for example, \""

                            -- As example we used 3 as instance count
                            , Rest.Naming.generateServerName model.serverName 3 1
                            , "\""
                            ]
                    ]
                )
                ST.PositionRight
            ]
        , Element.paragraph []
            [ Element.text <|
                String.join " "
                    [ "Exosphere can create up to"
                    , String.fromInt countAvailPerApp
                    , "at a time."
                    ]
            ]
        , case countAvailPerQuota of
            Just countAvailPerQuota_ ->
                Element.row [ Element.spacing spacer.px8 ]
                    [ Element.paragraph []
                        [ Element.text <|
                            String.join " "
                                [ "Your"
                                , context.localization.maxResourcesPerProject
                                , "supports up to"
                                , humanCount locale countAvailPerQuota_
                                , "of these."
                                ]
                        ]
                    , Style.Widgets.ToggleTip.toggleTip
                        context
                        (\countLimitsTipId -> SharedMsg <| SharedMsg.TogglePopover countLimitsTipId)
                        "countLimitsToggleTip"
                        (Element.column
                            [ Element.width (Element.fill |> Element.minimum 300)
                            , Element.spacing spacer.px8
                            ]
                            (Text.strong "Limited by:"
                                :: List.map
                                    (FlavorLimits.capacityMessage locale context.localization >> Text.body)
                                    limits
                            )
                        )
                        ST.PositionRight
                    ]

            Nothing ->
                Element.none
        , Element.row [ Element.spacing spacer.px12 ]
            [ Input.slider
                [ Element.height (Element.px 30)
                , Element.width (Element.px 100 |> Element.minimum 200)

                -- Here is where we're creating/styling the "track"
                , Element.behindContent
                    (Element.el
                        [ Element.width Element.fill
                        , Element.height (Element.px 2)
                        , Element.centerY
                        , Background.color (SH.toElementColor context.palette.neutral.icon)
                        , Border.rounded 2
                        ]
                        Element.none
                    )
                ]
                { onChange = \c -> GotCount <| round c
                , label = Input.labelHidden "How many?"
                , min = 1
                , max =
                    maxCount
                        -- A limit with no headroom left yields a capacity of zero,
                        -- which would otherwise put the maximum below the minimum.
                        |> max 1
                        |> toFloat
                , step = Just 1
                , value = toFloat model.count
                , thumb =
                    Input.defaultThumb
                }
            , Element.el
                [ Element.width Element.shrink ]
                (Element.text (humanCount locale model.count))
            , case countAvailPerQuota of
                Just countAvailPerQuota_ ->
                    if model.count == countAvailPerQuota_ then
                        Element.text ("(" ++ context.localization.maxResourcesPerProject ++ " max)")

                    else if model.count == countAvailPerApp then
                        Element.text "(max createable at a time)"

                    else
                        Element.none

                Nothing ->
                    Element.none
            ]
        , if model.count > maxCount then
            Element.column [ Element.spacing spacer.px8 ]
                [ invalidMessage context.palette <|
                    String.join " "
                        [ "This form asks for"
                        , humanCount locale model.count
                        , (context.localization.virtualComputer |> Helpers.String.pluralize) ++ ","
                        , "but at most"
                        , humanCount locale maxCount
                        , "can be created."
                        ]
                , if maxCount >= 1 then
                    Button.default
                        context.palette
                        { text = "Use " ++ humanCount locale maxCount
                        , onPress = Just (GotCount maxCount)
                        }

                  else
                    Element.none
                ]

          else
            Element.none
        ]


customWorkflowInput : View.Types.Context -> Project -> Model -> Element.Element Msg
customWorkflowInput context project model =
    if context.experimentalFeaturesEnabled then
        customWorkflowInputExperimental context project model

    else
        Element.none


workflowInputIsEmpty : ( String, String, String ) -> Bool
workflowInputIsEmpty ( repository, reference, path ) =
    [ repository
    , reference
    , path
    ]
        |> List.map String.trim
        |> List.all String.isEmpty


workflowInputIsValid : ( String, String, String ) -> Bool
workflowInputIsValid ( repository, reference, path ) =
    (repository /= "") && not (workflowInputIsEmpty ( repository, reference, path ))


customWorkflowInputExperimental : View.Types.Context -> Project -> Model -> Element.Element Msg
customWorkflowInputExperimental context project model =
    let
        workflowExplanationToggleTip =
            Style.Widgets.ToggleTip.toggleTip
                context
                (\workflowExplainationTipId -> SharedMsg <| SharedMsg.TogglePopover workflowExplainationTipId)
                (Helpers.String.hyphenate [ "workflowExplainationTip", project.auth.project.uuid ])
                (Element.column
                    [ Element.width
                        (Element.fill
                            |> Element.minimum 100
                        )
                    , Element.spacing spacer.px8
                    ]
                    [ Element.text "Any Binder™-compatible repository can be launched."
                    , Element.paragraph []
                        [ Element.text "See mybinder.org for more information"
                        ]
                    ]
                )
                ST.PositionRight

        experimentalTag =
            Tag.tag context.palette "Experimental"
    in
    Element.column
        [ Element.width Element.fill
        , Element.spacing spacer.px24
        ]
    <|
        (Input.radioRow [ Element.spacing spacer.px32 ]
            { label =
                Input.labelAbove VH.radioLabelAttributes
                    (Element.row [ Element.spacing spacer.px8 ]
                        [ Text.text Text.Emphasized
                            []
                            ("Launch a workflow in the " ++ context.localization.virtualComputer)
                        , experimentalTag
                        , workflowExplanationToggleTip
                        ]
                    )
            , onChange = GotIncludeWorkflow
            , options =
                [ Input.option False (Element.text "No")
                , Input.option True (Element.text "Yes")

                {- -}
                ]
            , selected = Just model.includeWorkflow
            }
            :: (if model.includeWorkflow then
                    let
                        displayRepoInputError =
                            model.workflowInputRepository == "" && model.workflowInputIsValid == Just False

                        repoInputLabel =
                            VH.requiredLabel context.palette (Element.text "DOI or Git repository URL")

                        repoInputHelperText =
                            if displayRepoInputError then
                                invalidMessage context.palette "Required"

                            else
                                Element.none

                        inputValidationStatusAttributes =
                            if displayRepoInputError then
                                VH.invalidInputAttributes context.palette

                            else
                                []

                        repoInput =
                            Element.column [ Element.width Element.fill, Element.spacing spacer.px12 ]
                                [ Input.text
                                    (Events.onLoseFocus GotWorkflowInputLoseFocus
                                        :: (VH.inputItemAttributes context.palette
                                                ++ inputValidationStatusAttributes
                                           )
                                    )
                                    { text = model.workflowInputRepository
                                    , placeholder =
                                        Just
                                            (Input.placeholder
                                                []
                                                (Element.text "Example, https://github.com/binder-examples/minimal-dockerfile")
                                            )
                                    , onChange =
                                        GotWorkflowRepository
                                    , label = Input.labelAbove [] repoInputLabel
                                    }
                                , repoInputHelperText
                                ]

                        referenceInput =
                            Input.text
                                (VH.inputItemAttributes context.palette
                                    ++ [ Events.onLoseFocus GotWorkflowInputLoseFocus ]
                                )
                                { text = model.workflowInputReference
                                , placeholder =
                                    Just
                                        (Input.placeholder
                                            []
                                            (Element.text "Example, HEAD")
                                        )
                                , onChange =
                                    GotWorkflowReference
                                , label = Input.labelAbove [] (Element.text "Git reference (branch, tag, or commit)")
                                }

                        sourcePathInput =
                            let
                                pathInputLabel =
                                    "Path to open"
                            in
                            Element.column
                                [ Element.width Element.fill
                                , Element.spacing spacer.px12
                                ]
                                [ Element.text pathInputLabel
                                , Input.text
                                    (VH.inputItemAttributes context.palette
                                        ++ [ Events.onLoseFocus GotWorkflowInputLoseFocus ]
                                    )
                                    { text = model.workflowInputPath
                                    , placeholder =
                                        Just
                                            (Input.placeholder
                                                []
                                                (Element.text "Example, /rstudio")
                                            )
                                    , onChange =
                                        GotWorkflowPath
                                    , label = Input.labelHidden pathInputLabel
                                    }
                                ]
                    in
                    [ Element.column
                        [ Element.width Element.fill
                        , Element.spacing spacer.px24
                        ]
                        [ repoInput
                        , referenceInput
                        , sourcePathInput
                        ]
                    ]

                else
                    [ Element.none ]
               )
        )


openStackCredentialInjectionInput : View.Types.Context -> Project -> Model -> Element.Element Msg
openStackCredentialInjectionInput context project model =
    if context.experimentalFeaturesEnabled then
        case project.secret of
            ApplicationCredential _ ->
                openStackCredentialInjectionInputExperimental context model

            NoProjectSecret ->
                Element.none

    else
        Element.none


openStackCredentialInjectionInputExperimental : View.Types.Context -> Model -> Element.Element Msg
openStackCredentialInjectionInputExperimental context model =
    let
        experimentalTag =
            Tag.tag context.palette "Experimental"
    in
    Element.column
        [ Element.width Element.fill
        , Element.spacing spacer.px12
        ]
        [ Input.radioRow [ Element.spacing spacer.px32 ]
            { label =
                Input.labelAbove VH.radioLabelAttributes
                    (Element.wrappedRow [ Element.spacing spacer.px8 ]
                        [ Text.text Text.Emphasized [] ("Write OpenStack " ++ Helpers.String.pluralize context.localization.credential ++ " to this " ++ context.localization.virtualComputer)
                        , experimentalTag
                        ]
                    )
            , onChange = GotInjectOpenStackCredentials
            , options =
                [ Input.option False (Element.text "No")
                , Input.option True (Element.text "Yes")

                {- -}
                ]
            , selected = Just model.injectOpenStackCredentials
            }
        , if model.injectOpenStackCredentials then
            Alert.alert []
                context.palette
                { state = Alert.Warning
                , showIcon = True
                , showContainer = True
                , content =
                    Element.paragraph []
                        [ Element.text "This writes an OpenStack application "
                        , Element.text context.localization.credential
                        , Element.text " to "
                        , Element.text "/home/exouser/openrc.sh"
                        , Element.text " and "
                        , Element.text "/home/exouser/.config/openstack/clouds.yaml"
                        , Element.text ". Anyone who can read "
                        , Element.text context.localization.virtualComputer
                        , Element.text " user data, cloud-init state, backups, snapshots, or files as root can use it to access this "
                        , Element.text context.localization.unitOfTenancy
                        , Element.text "."
                        ]
                }

          else
            Element.none
        ]


desktopEnvironmentPicker : View.Types.Context -> Project -> Model -> Element.Element Msg
desktopEnvironmentPicker context project model =
    let
        imageSpecificMessage : Maybe String
        imageSpecificMessage =
            GetterSetters.imageLookup project model.imageUuid
                |> Maybe.andThen GetterSetters.imageGetDesktopMessage

        messages : List (Element.Element Msg)
        messages =
            [ -- Prefer image-specific message, failing that show a cloud-specific message, failing that show a generic message
              (case imageSpecificMessage of
                Just "" ->
                    -- Empty string, cloud operator wants to hide message entirely
                    Nothing

                Just message ->
                    Just message

                Nothing ->
                    let
                        cloudSpecificMessage : Maybe String
                        cloudSpecificMessage =
                            GetterSetters.cloudSpecificConfigLookup context.cloudSpecificConfigs project
                                |> Maybe.andThen .desktopMessage
                    in
                    case cloudSpecificMessage of
                        Just "" ->
                            -- Empty string, cloud operator wants to hide message entirely
                            Nothing

                        Just message ->
                            Just message

                        Nothing ->
                            let
                                genericMessage : String
                                genericMessage =
                                    String.join " "
                                        [ context.localization.graphicalDesktopEnvironment
                                            |> Helpers.String.capitalizeWord
                                        , "works for"
                                        , context.localization.staticRepresentationOfBlockDeviceContents
                                            |> Helpers.String.pluralize
                                        , "based on Ubuntu (20.04 or newer), Rocky Linux, or AlmaLinux. If you selected a different operating system, it may not work. Also, if selected"
                                        , context.localization.staticRepresentationOfBlockDeviceContents
                                        , "does not have a desktop environment pre-installed,"
                                        , context.localization.virtualComputer
                                        , "may take a long time to deploy."
                                        ]
                            in
                            Just genericMessage
              )
                |> Maybe.map Element.text
            , let
                warningMaxGB =
                    12

                rootDiskWarnText =
                    String.join " "
                        [ "Warning: root disk may be too small for a graphical desktop environment. Please select"
                        , Helpers.String.indefiniteArticle context.localization.virtualComputerHardwareConfig
                        , context.localization.virtualComputerHardwareConfig
                        , "with"
                        , Helpers.String.indefiniteArticle <| String.fromInt warningMaxGB
                        , String.fromInt warningMaxGB
                        , "GB or larger root disk, or select a volume-backed root disk at least"
                        , String.fromInt warningMaxGB
                        , "GB in size."
                        ]
              in
              case model.volSizeTextInput of
                Nothing ->
                    case model.selectedFlavor of
                        WithSelectedFlavor flavor ->
                            if flavor.disk_root < warningMaxGB then
                                Just <| Element.text rootDiskWarnText

                            else
                                Nothing

                        _ ->
                            Nothing

                Just numericTextInput ->
                    case numericTextInput of
                        ValidNumericTextInput rootVolSize ->
                            if rootVolSize < warningMaxGB then
                                Just <| Element.text rootDiskWarnText

                            else
                                Nothing

                        _ ->
                            Nothing
            ]
                |> List.filterMap identity
    in
    Element.column [ Element.spacing spacer.px12 ]
        [ Input.radioRow [ Element.spacing spacer.px32 ]
            { label =
                Input.labelAbove
                    VH.radioLabelAttributes
                    (Text.strong <|
                        String.concat
                            [ "Enable "
                            , context.localization.graphicalDesktopEnvironment
                            , "?"
                            ]
                    )
            , onChange = GotDeployDesktopEnvironment
            , options =
                [ Input.option False (Element.text "No")
                , Input.option True (Element.text "Yes")
                ]
            , selected = Just model.deployDesktopEnvironment
            }
        , if model.deployDesktopEnvironment && not (List.isEmpty messages) then
            Alert.alert []
                context.palette
                { state = Alert.Info
                , showIcon = False
                , showContainer = True
                , content =
                    Element.column
                        [ Element.spacing spacer.px12, Element.width Element.fill ]
                        (List.map (\message -> Element.paragraph [] [ message ]) messages)
                }

          else
            Element.none
        ]


guacamolePicker : View.Types.Context -> Model -> Element.Element Msg
guacamolePicker context model =
    case model.deployGuacamole of
        Nothing ->
            Element.text <|
                String.concat
                    [ "Guacamole deployment is not supported for this "
                    , context.localization.openstackWithOwnKeystone
                    , "."
                    ]

        Just deployGuacamole ->
            Input.radioRow [ Element.spacing spacer.px32 ]
                { label =
                    Input.labelAbove
                        VH.radioLabelAttributes
                        (Text.strong "Deploy Guacamole for easy remote access?")
                , onChange = \new -> GotDeployGuacamole <| Just new
                , options =
                    [ Input.option True (Element.text "Yes")
                    , Input.option False (Element.text "No")

                    {- -}
                    ]
                , selected = Just deployGuacamole
                }


skipOperatingSystemUpdatesPicker : View.Types.Context -> Model -> Element.Element Msg
skipOperatingSystemUpdatesPicker context model =
    Element.column [ Element.spacing spacer.px12 ]
        [ Input.radioRow [ Element.spacing spacer.px32 ]
            { label =
                Input.labelAbove
                    VH.radioLabelAttributes
                    (Text.strong "Install operating system updates?")
            , onChange = GotInstallOperatingSystemUpdates
            , options =
                [ Input.option True (Element.text "Yes")
                , Input.option False (Element.text "No")

                {- -}
                ]
            , selected = Just model.installOperatingSystemUpdates
            }
        , if not model.installOperatingSystemUpdates then
            Alert.alert []
                context.palette
                { state = Alert.Warning
                , showIcon = True
                , showContainer = True
                , content =
                    Element.paragraph []
                        [ Element.text <|
                            String.concat
                                [ "Skipping operating system updates is a security risk, especially when launching "
                                , Helpers.String.indefiniteArticle context.localization.virtualComputer
                                , " "
                                , context.localization.virtualComputer
                                , " from an older "
                                , context.localization.staticRepresentationOfBlockDeviceContents
                                , ". Do not use this "
                                , context.localization.virtualComputer
                                , " for any sensitive information or workloads."
                                ]
                        ]
                }

          else
            Element.none
        ]


{-| The network, if it is external (`router:external`). An instance on such a network gets its address straight
from it, so a floating IP doesn't apply. That address is often public, but some provider networks hand out private ones.
-}
externalNetwork : Project -> Maybe OSTypes.NetworkUuid -> Maybe OSTypes.Network
externalNetwork project maybeNetworkUuid =
    maybeNetworkUuid
        |> Maybe.andThen
            (\networkUuid ->
                RDPP.withDefault [] project.networks
                    |> List.filter (\network -> network.uuid == networkUuid && network.isExternal)
                    |> List.head
            )


{-| The floating IP option Create asks for on the given network: none on an external network, whatever the
form holds, since the instance gets its address straight from it.
-}
floatingIpOptionForNetwork : Project -> OSTypes.NetworkUuid -> FloatingIpOption -> FloatingIpOption
floatingIpOptionForNetwork project networkUuid floatingIpOption =
    case externalNetwork project (Just networkUuid) of
        Just _ ->
            DoNotUseFloatingIp

        Nothing ->
            floatingIpOption


{-| Whether Create waits for the project's networks to load before it can use the network the form holds. A link can
choose a network before they load, and only they say whether it is external, where the form shows a notice and Create
asks for no floating IP. Networks loaded earlier don't settle it if they lack the form's network and a refresh is under
way, since the network may be new. If they fail to load, Create doesn't wait, and the form can't show the notice.
-}
awaitingNetworks : RDPP.RemoteDataPlusPlus error (List OSTypes.Network) -> Maybe OSTypes.NetworkUuid -> Bool
awaitingNetworks networks networkUuid =
    case ( networkUuid, networks.data, networks.refreshStatus ) of
        ( Just _, RDPP.DontHave, RDPP.Loading ) ->
            True

        ( Just _, RDPP.DontHave, RDPP.NotLoading Nothing ) ->
            True

        ( Just uuid, RDPP.DoHave loadedNetworks _, RDPP.Loading ) ->
            not (List.any (\network_ -> network_.uuid == uuid) loadedNetworks)

        _ ->
            False


floatingIpDoesNotApplyText : View.Types.Context -> String
floatingIpDoesNotApplyText context =
    String.join " "
        [ Helpers.String.capitalizeWord (Helpers.String.indefiniteArticle context.localization.floatingIpAddress)
        , context.localization.floatingIpAddress
        , "doesn't apply on this network."
        ]


{-| Say when the chosen network is external, whether Exosphere or the user chose it. It shows outside the
advanced options, where the network and floating IP pickers are, so the user sees it before creating.
-}
externalNetworkNotice : View.Types.Context -> Project -> Model -> Element.Element Msg
externalNetworkNotice context project model =
    case externalNetwork project model.networkUuid of
        Just network ->
            Alert.alert []
                context.palette
                { state = Alert.Info
                , showIcon = True
                , showContainer = True
                , content = Element.paragraph [] [ Element.text (externalNetworkNoticeText context.localization network) ]
                }

        Nothing ->
            Element.none


externalNetworkNoticeText : HelperTypes.Localization -> OSTypes.Network -> String
externalNetworkNoticeText localization network =
    String.concat
        [ localization.virtualComputer |> Helpers.String.pluralize |> Helpers.String.capitalizeWord
        , " on "
        , VH.resourceName (Just network.name) network.uuid
        , " get their IP address straight from this external network, so "
        , Helpers.String.indefiniteArticle localization.floatingIpAddress
        , " "
        , localization.floatingIpAddress
        , " doesn't apply. If that address is public, they can be reached from the internet."
        ]


networkPicker : View.Types.Context -> Project -> Model -> Element.Element Msg
networkPicker context project model =
    let
        guidance =
            case ( Helpers.newServerNetworkOptions project, model.networkUuid ) of
                ( AutoSelectedNetwork chosenUuid, Just networkUuid ) ->
                    if networkUuid == chosenUuid then
                        Alert.alert [ Element.padding 0 ]
                            context.palette
                            { state = Alert.Info
                            , showIcon = True
                            , showContainer = False
                            , content =
                                Element.paragraph []
                                    [ Element.text "Exosphere chose this network for you. Please only change this if you know what you are doing." ]
                            }

                    else
                        Alert.alert []
                            context.palette
                            { state = Alert.Warning
                            , showIcon = True
                            , showContainer = True
                            , content =
                                Element.paragraph []
                                    [ Element.text <|
                                        "This isn't the network Exosphere chose. Make sure the "
                                            ++ context.localization.virtualComputer
                                            ++ " can still be reached on it."
                                    ]
                            }

                ( AutoSelectedNetwork _, Nothing ) ->
                    invalidMessage context.palette "Please choose a network."

                ( ManualNetworkSelection, Nothing ) ->
                    invalidMessage context.palette "Please choose a network."

                ( NoneAvailable, _ ) ->
                    invalidMessage context.palette <|
                        "No networks are available. Please contact your "
                            ++ context.localization.openstackWithOwnKeystone
                            ++ " administrator."

                _ ->
                    Element.none

        picker =
            let
                networkAsInputOption network =
                    ( network.uuid, VH.resourceName (Just network.name) network.uuid )
            in
            Style.Widgets.Select.select
                []
                context.palette
                { label = "Choose a Network"
                , onChange = \networkUuid -> GotNetworkUuid networkUuid
                , options =
                    case project.networks.data of
                        RDPP.DoHave networks _ ->
                            List.map networkAsInputOption networks

                        RDPP.DontHave ->
                            []
                , selected = model.networkUuid
                }
    in
    Element.column
        [ Element.spacing spacer.px12 ]
        [ VH.requiredLabel context.palette
            (Text.strong "Network")
        , guidance
        , picker
        ]


floatingIpPicker : View.Types.Context -> Project -> Model -> Element.Element Msg
floatingIpPicker context project model =
    case externalNetwork project model.networkUuid of
        Just _ ->
            Element.column
                [ Element.spacing spacer.px12 ]
                [ Text.strong <|
                    Helpers.String.toTitleCase context.localization.floatingIpAddress
                , Element.paragraph [] [ Element.text (floatingIpDoesNotApplyText context) ]
                ]

        Nothing ->
            floatingIpOptionPicker context project model


floatingIpOptionPicker : View.Types.Context -> Project -> Model -> Element.Element Msg
floatingIpOptionPicker context project model =
    let
        optionPicker =
            let
                options =
                    [ Input.option Automatic (Element.text "Automatic")
                    , Input.option (UseFloatingIp CreateNewFloatingIp Unknown)
                        (Element.text <|
                            String.join " "
                                [ "Assign"
                                , Helpers.String.indefiniteArticle context.localization.floatingIpAddress
                                , context.localization.floatingIpAddress
                                , "to this"
                                , context.localization.virtualComputer
                                ]
                        )
                    , Input.option DoNotUseFloatingIp
                        (Element.text <|
                            String.join " "
                                [ "Do not create or assign"
                                , Helpers.String.indefiniteArticle context.localization.floatingIpAddress
                                , context.localization.floatingIpAddress
                                ]
                        )
                    ]
            in
            Input.radio [ Element.spacing spacer.px4 ]
                { label =
                    Input.labelHidden <|
                        String.join " "
                            [ "Choose"
                            , Helpers.String.indefiniteArticle context.localization.floatingIpAddress
                            , context.localization.floatingIpAddress
                            , "option"
                            ]
                , onChange = GotFloatingIpCreationOption
                , options =
                    options
                , selected = Just model.floatingIpCreationOption
                }

        reuseOptionPicker =
            case model.floatingIpCreationOption of
                UseFloatingIp reuseOption _ ->
                    let
                        unassignedFloatingIpOptions =
                            unassignedFloatingIps project
                                |> List.map
                                    (\ip ->
                                        Input.option
                                            (UseExistingFloatingIp ip.uuid)
                                            (Element.text <| String.join " " [ "Use existing", ip.address ])
                                    )

                        options =
                            List.concat
                                [ [ Input.option
                                        CreateNewFloatingIp
                                        (Element.text <|
                                            String.join " " [ "Create a new", context.localization.floatingIpAddress ]
                                        )
                                  ]
                                , unassignedFloatingIpOptions
                                ]
                    in
                    Element.column
                        [ Element.spacing spacer.px12 ]
                        [ Text.strong <|
                            String.join " "
                                [ Helpers.String.toTitleCase context.localization.floatingIpAddress
                                , "Reuse Option"
                                ]
                        , Input.radio [ Element.spacing spacer.px4 ]
                            { label =
                                Input.labelHidden <|
                                    String.join " "
                                        [ "Choose whether to create a new"
                                        , context.localization.floatingIpAddress
                                        , "or re-use an existing one"
                                        ]
                            , onChange = \option -> GotFloatingIpCreationOption <| UseFloatingIp option Unknown
                            , options = options
                            , selected =
                                Just reuseOption
                            }
                        ]

                _ ->
                    Element.none
    in
    Element.column [ Element.spacing spacer.px24 ]
        [ Element.column
            [ Element.spacing spacer.px12 ]
            [ Text.strong <|
                Helpers.String.toTitleCase context.localization.floatingIpAddress
            , optionPicker
            ]
        , reuseOptionPicker
        ]


keypairPicker : View.Types.Context -> Project -> Model -> Element.Element Msg
keypairPicker context project model =
    let
        keypairNameAsOption keypairName =
            Input.option (Just keypairName) (Element.text keypairName)

        noneOption =
            Input.option Nothing (Element.text "None")

        promptText =
            String.join " "
                [ "Choose"
                , Helpers.String.indefiniteArticle context.localization.pkiPublicKeyForSsh
                , context.localization.pkiPublicKeyForSsh
                ]

        renderKeypairs keypairs =
            if List.isEmpty keypairs then
                Text.p []
                    [ Element.text <|
                        String.concat
                            [ "(This "
                            , context.localization.unitOfTenancy
                            , " has no "
                            , context.localization.pkiPublicKeyForSsh
                                |> Helpers.String.pluralize
                            , " to choose from, but you can still create "
                            , Helpers.String.indefiniteArticle context.localization.virtualComputer
                            , " "
                            , context.localization.virtualComputer
                            , "!)"
                            ]
                    ]

            else
                keypairNamesRadio (List.map .name keypairs)

        keypairNamesRadio keypairNames =
            Input.radio [ Element.spacing spacer.px4 ]
                { label = Input.labelHidden promptText
                , onChange = \keypairName -> GotKeypairName <| keypairName
                , options = noneOption :: List.map keypairNameAsOption keypairNames
                , selected = Just model.keypairName
                }

        renderedKeypairs =
            VH.renderRDPP
                context
                project.keypairs
                (Helpers.String.pluralize context.localization.pkiPublicKeyForSsh)
                renderKeypairs
    in
    Element.column
        [ Element.spacing spacer.px12 ]
        [ Text.strong promptText
        , if keypairChoiceWithoutKeys project model then
            Element.column [ Element.spacing spacer.px12 ]
                [ renderedKeypairs
                , keypairNamesRadio (model.keypairName |> Maybe.map List.singleton |> Maybe.withDefault [])
                ]

          else
            renderedKeypairs
        , let
            text =
                String.concat [ "Upload a new ", context.localization.pkiPublicKeyForSsh ]
          in
          Element.link []
            { url = Route.toUrl context.urlPathPrefix (Route.ProjectRoute (GetterSetters.projectIdentifier project) <| Route.KeypairCreate (Just (routeParams model)))
            , label =
                Widget.iconButton
                    (SH.materialStyle context.palette).button
                    { text = text
                    , icon =
                        Element.row
                            [ Element.spacing spacer.px4 ]
                            [ Element.text text
                            , featherIcon [] Icons.chevronRight
                            ]
                    , onPress =
                        Just <| NoOp
                    }
            }
        , keptOnUploadNotice context model
        ]


{-| Confirms a key uploaded on the way here, since the upload page returns straight to this form.
-}
uploadedKeypairNotice : View.Types.Context -> Model -> Element.Element Msg
uploadedKeypairNotice context model =
    case model.uploadedKeypairName of
        Just keypairName ->
            Alert.alert [ Element.width (Element.maximum 600 Element.fill) ]
                context.palette
                { state = Alert.Success
                , showIcon = True
                , showContainer = True
                , content =
                    Element.paragraph []
                        [ Element.text ("Uploaded " ++ context.localization.pkiPublicKeyForSsh ++ " ")
                        , Text.strong keypairName
                        , Element.text (" and chose it for this " ++ context.localization.virtualComputer ++ ".")
                        ]
                }

        Nothing ->
            Element.none


{-| The outcome of Copy form link.
-}
linkCopyNote : View.Types.Context -> Model -> HelperTypes.LinkCopy -> Element.Element Msg
linkCopyNote context model linkCopy =
    if linkCopy.copied then
        validMessage context.palette (linkCopyMessage context.localization model linkCopy)

    else
        warningMessage context.palette (linkCopyMessage context.localization model linkCopy)


{-| Explains what the link does even when the copy failed, since the user shares the link they copy
by hand all the same.
-}
linkCopyMessage : HelperTypes.Localization -> Model -> HelperTypes.LinkCopy -> String
linkCopyMessage localization model linkCopy =
    String.join " " <|
        List.filterMap identity
            [ if linkCopy.copied then
                Just "Link copied."

              else
                Just "Couldn't copy the link. Copy it from the box below."
            , Just
                ("Anyone already logged in to this "
                    ++ localization.unitOfTenancy
                    ++ " can use it to open this form with your current choices filled in."
                )
            , case sharedLinkLeavesOut model of
                [] ->
                    Nothing

                leftOut ->
                    Just
                        ("It leaves out "
                            ++ Helpers.String.itemsListToString (List.map (describeLeftOut localization) leftOut)
                            ++ ", so those start at their defaults."
                        )
            , Just
                (if model.count > 1 then
                    "Each person who uses it creates "
                        ++ String.fromInt model.count
                        ++ " "
                        ++ Helpers.String.pluralizeCount model.count localization.virtualComputer
                        ++ "."

                 else
                    "Each person who uses it creates their own " ++ localization.virtualComputer ++ "."
                )
            ]


{-| The copy button beside the field uses clipboard.js, which copies with `document.execCommand` from
the user's click rather than through the Clipboard API, so it can succeed where `copyLink` was
refused, for example outside a secure context, where the Clipboard API is missing (MDN,
Clipboard.writeText: "Writing to the clipboard can only be done in a secure context"). It copies only
on a click, though, so the field stays focusable for keyboard users to select and copy the link.
-}
linkToCopyByHand : View.Types.Context -> HelperTypes.LinkCopy -> Element.Element Msg
linkToCopyByHand context linkCopy =
    let
        copyable =
            copyableTextAccessory context.palette linkCopy.text
    in
    Element.row
        [ Element.spacing spacer.px8, Element.width Element.fill ]
        [ Input.text
            [ Element.htmlAttribute (Html.Attributes.readonly True)
            , Text.fontSize Text.Small
            , copyable.id
            ]
            { onChange = \_ -> NoOp
            , text = linkCopy.text
            , placeholder = Nothing
            , label = Input.labelHidden "Link to this form"
            }
        , copyable.accessory
        ]


{-| Uploading a key goes back to this form through its URL, which leaves out cloud-init user data, the
workflow and writing credentials to the instance, so warn the user when they stand to lose them.
-}
keptOnUploadNotice : View.Types.Context -> Model -> Element.Element Msg
keptOnUploadNotice context model =
    let
        lost =
            notInUrl model |> List.map (describeLeftOut context.localization)
    in
    if List.isEmpty lost then
        Element.none

    else
        warningMessage context.palette <|
            "Uploading a new "
                ++ context.localization.pkiPublicKeyForSsh
                ++ " returns you to this form with everything kept except "
                ++ Helpers.String.itemsListToString lost
                ++ "."


{-| The security group Create will use: the one chosen, or Exosphere's default when none is chosen or
the chosen one is not among the project's groups, as the create request itself falls back to.
-}
effectiveSecurityGroup : View.Types.Context -> Project -> Model -> Maybe OSTypes.SecurityGroup
effectiveSecurityGroup context project model =
    case model.securityGroupUuid |> Maybe.andThen (GetterSetters.securityGroupLookup project) of
        Just securityGroup ->
            Just securityGroup

        Nothing ->
            RDPP.withDefault [] project.securityGroups
                |> List.filter (isDefaultSecurityGroup context project)
                |> List.head


securityGroupPicker : View.Types.Context -> Project -> Model -> Element.Element Msg
securityGroupPicker context project model =
    let
        maybeEffectiveSecurityGroup =
            effectiveSecurityGroup context project model

        securityGroupAsOption : OSTypes.SecurityGroup -> Input.Option (Maybe String) Msg
        securityGroupAsOption securityGroup =
            let
                description =
                    Maybe.withDefault "" securityGroup.description

                extraInfo =
                    if String.isEmpty description then
                        ""

                    else
                        " - " ++ description

                rulesTable securityGroupUuid =
                    SecurityGroupRulesTable.view context project securityGroupUuid
            in
            Input.option (Just securityGroup.uuid)
                (Element.row []
                    [ Element.el
                        [ Element.width <| Element.maximum 600 <| Element.fill, Element.htmlAttribute <| Html.Attributes.style "min-width" "0" ]
                        (VH.ellipsizedText (securityGroup.name ++ extraInfo))
                    , Style.Widgets.ToggleTip.toggleTip
                        context
                        (SharedMsg << SharedMsg.TogglePopover)
                        (Helpers.String.hyphenate
                            [ "securityGroupRulesId"
                            , project.auth.project.uuid
                            , securityGroup.uuid
                            ]
                        )
                        (rulesTable securityGroup.uuid)
                        ST.PositionRight
                    ]
                )

        promptText =
            String.join " "
                [ "Choose"
                , Helpers.String.indefiniteArticle context.localization.securityGroup
                , context.localization.securityGroup
                ]

        renderSecurityGroups securityGroups =
            let
                -- `withProjectSecurityGroups` falls back to the default for any group not offered here.
                presets =
                    securityGroups
                        |> List.filter (securityGroupTaggedAs securityGroupExoTags.preset)

                defaults =
                    securityGroups
                        |> List.filter (isDefaultSecurityGroup context project)
            in
            Input.radio [ Element.spacing spacer.px4 ]
                { label = Input.labelHidden promptText
                , onChange = \securityGroupUuid -> GotSecurityGroupUuid <| securityGroupUuid
                , options = List.map securityGroupAsOption (defaults ++ presets)
                , selected = Just (Maybe.map .uuid maybeEffectiveSecurityGroup)
                }

        connectivityWarningView =
            let
                maybeSecurityGroupRules =
                    Maybe.map .rules maybeEffectiveSecurityGroup

                { isConnectivityBroken, connectivityChecks } =
                    VH.isConnectivityBroken context
                        (maybeSecurityGroupRules |> Maybe.withDefault [])
                        { guacamoleRequired = model.deployGuacamole == Just True, vncRequired = model.deployDesktopEnvironment }
            in
            if isConnectivityBroken && maybeSecurityGroupRules /= Nothing then
                Alert.alert []
                    context.palette
                    { state = Alert.Warning
                    , showIcon = True
                    , showContainer = True
                    , content =
                        Element.column [ Element.spacing spacer.px8 ] <|
                            List.map Text.body <|
                                ("The selected "
                                    ++ context.localization.securityGroup
                                    ++ " may result in "
                                    ++ context.localization.virtualComputer
                                    ++ " setup problems:"
                                )
                                    :: (connectivityChecks
                                            |> List.filter (\( _, permitted ) -> not permitted)
                                            |> List.map
                                                (\( c, _ ) ->
                                                    " • "
                                                        ++ Maybe.withDefault "Other connections" c.description
                                                        ++ " may be blocked."
                                                )
                                       )
                    }

            else
                Element.none
    in
    Element.column
        [ Element.spacing spacer.px12 ]
        [ Text.strong promptText
        , VH.renderRDPP
            context
            project.securityGroups
            (Helpers.String.pluralize context.localization.securityGroup)
            renderSecurityGroups
        , connectivityWarningView
        ]


securityGroupCollisionWarning : View.Types.Context -> Project -> Element.Element Msg
securityGroupCollisionWarning context project =
    let
        duplicatedNames =
            case project.securityGroups.data of
                RDPP.DoHave securityGroups _ ->
                    duplicatedValuesBy
                        (\sg -> String.toLower sg.name)
                        securityGroups

                RDPP.DontHave ->
                    []
    in
    if not (List.isEmpty duplicatedNames) then
        Alert.alert []
            context.palette
            { state = Alert.Warning
            , showIcon = True
            , showContainer = True
            , content =
                Element.column [ Element.width Element.fill, Element.spacing spacer.px12 ]
                    [ Text.p [] <|
                        List.map Text.body <|
                            [ "This "
                                ++ context.localization.unitOfTenancy
                                ++ " has multiple "
                                ++ Helpers.String.pluralize context.localization.securityGroup
                                ++ " with the same name. "
                            , "This may result in "
                                ++ context.localization.virtualComputer
                                ++ " setup problems. "
                            , "Please ask your " ++ context.localization.openstackWithOwnKeystone ++ " administrator to rename or remove duplicates of:"
                            ]
                    , Text.p [] <| List.map (\name -> Text.body (" • " ++ name)) duplicatedNames
                    ]
            }

    else
        Element.none


projectDefaultSecurityGroupNote : View.Types.Context -> Project -> Model -> Element.Element Msg
projectDefaultSecurityGroupNote context project model =
    case GetterSetters.newServerSecurityGroupName context project model.securityGroupUuid of
        Just _ ->
            Element.none

        Nothing ->
            Alert.alert []
                context.palette
                { state = Alert.Warning
                , showIcon = True
                , showContainer = True
                , content =
                    Text.p []
                        [ Text.body <|
                            String.concat
                                [ "Your "
                                , context.localization.maxResourcesPerProject
                                , " doesn't allow Exosphere to create its "
                                , context.localization.securityGroup
                                , " in this "
                                , context.localization.unitOfTenancy
                                , ", so new "
                                , Helpers.String.pluralize context.localization.virtualComputer
                                , " will use the "
                                , context.localization.unitOfTenancy
                                , "'s default "
                                , context.localization.securityGroup
                                , ". Check that it allows SSH and any other access you need."
                                ]
                        ]
                }


userDataInput : View.Types.Context -> Model -> Element.Element Msg
userDataInput context model =
    let
        cloudConfigExplainer : Element.Element Msg
        cloudConfigExplainer =
            let
                cloudInit =
                    Link.externalLink context.palette "https://cloudinit.readthedocs.io/en/latest/index.html" "cloud-init"

                instance =
                    Element.text context.localization.virtualComputer

                cloudConfigExamplesTooltip =
                    Style.Widgets.ToggleTip.toggleTip
                        context
                        (\toggleId -> SharedMsg (SharedMsg.TogglePopover toggleId))
                        "ServerCreate-cloud-config-examples-tooltip"
                        (Element.el
                            [ Text.fontSize Text.Body
                            , Element.width (Element.px 250)
                            ]
                            (let
                                examples =
                                    Link.externalLink context.palette "https://cloudinit.readthedocs.io/en/latest/reference/examples.html" "examples"
                             in
                             Element.paragraph []
                                [ Element.text "Other configuration "
                                , examples
                                , Element.text "."
                                ]
                            )
                        )
                        ST.PositionTopLeft
            in
            Element.paragraph []
                [ Element.text "This "
                , cloudInit
                , cloudConfigExamplesTooltip
                , Element.text " config describes how to provision the "
                , instance
                , Element.text ". It's provided here to permit specific changes in rare circumstances; please modify it cautiously."
                ]

        cloudConfigWarning : Element.Element Msg
        cloudConfigWarning =
            Alert.alert []
                context.palette
                { state = Alert.Warning
                , showIcon = True
                , showContainer = True
                , content =
                    let
                        t =
                            Element.text

                        graphicalDesktop =
                            t context.localization.graphicalDesktopEnvironment

                        terminal =
                            t context.localization.commandDrivenTextInterface
                    in
                    Element.paragraph []
                        [ t "By editing this it's possible to break various Exosphere features like ", graphicalDesktop, t ", ", terminal, t ", usage graphs, setup status, etc." ]
                }

        receiveUserDataTemplate : String -> Msg
        receiveUserDataTemplate =
            GotUserDataTemplate

        copyable =
            copyableTextAccessory context.palette model.userDataTemplate
    in
    Element.column
        [ Element.spacing spacer.px12 ]
        [ Text.strong
            (Helpers.String.toTitleCase context.localization.cloudInitData)
        , cloudConfigExplainer
        , cloudConfigWarning
        , Element.row
            [ Element.spacing spacer.px8 ]
            [ Input.multiline
                (VH.inputItemAttributes context.palette
                    ++ [ Element.width Element.fill
                       , Element.height (Element.px 500)
                       , Element.spacing spacer.px4
                       , Text.fontFamily Text.Mono
                       ]
                    ++ Text.typographyAttrs Tiny
                    ++ [ copyable.id ]
                )
                { onChange = receiveUserDataTemplate
                , text = model.userDataTemplate
                , placeholder =
                    Just
                        (Input.placeholder []
                            (Element.text <|
                                String.join
                                    " "
                                    [ "#!/bin/bash\n\n# Your"
                                    , context.localization.cloudInitData
                                    , "here"
                                    ]
                            )
                        )
                , label =
                    Input.labelHidden <| Helpers.String.toTitleCase context.localization.cloudInitData
                , spellcheck = False
                }
            , copyable.accessory
            ]
        ]


minimumImageSizeGb : Project -> OSTypes.ImageUuid -> Maybe Int
minimumImageSizeGb project imageUuid =
    Maybe.map
        (\image ->
            Basics.max
                (image.size |> Maybe.withDefault 0 |> Helpers.Units.bytesToGiB)
                (image.minDiskGB |> Maybe.withDefault 0)
        )
        (GetterSetters.imageLookup project imageUuid)


compareDiskSize : Project -> Model -> Helpers.ValidationResult.ValidationResult Int
compareDiskSize project model =
    let
        minimumImageSize : Maybe Int
        minimumImageSize =
            minimumImageSizeGb project model.imageUuid

        selectedDiskSize : Maybe Int
        selectedDiskSize =
            case model.volSizeTextInput of
                Nothing ->
                    case model.selectedFlavor of
                        WithSelectedFlavor flavor ->
                            Just <| .disk_root flavor

                        _ ->
                            Nothing

                Just volSize ->
                    NumericTextInput.toMaybe volSize

        isDiskSizeEnough : Int -> Int -> Helpers.ValidationResult.ValidationResult Int
        isDiskSizeEnough disk imageMin =
            if disk >= imageMin then
                Helpers.ValidationResult.Accepted

            else
                Helpers.ValidationResult.Rejected { acceptable = imageMin, actual = disk }
    in
    Maybe.map2 isDiskSizeEnough selectedDiskSize minimumImageSize
        |> Maybe.withDefault Helpers.ValidationResult.Unknown
