module Tests.Page.ServerCreate exposing (externalNetworkSuite, formFieldsSuite, keypairCheckSuite, keypairUploadConfirmationSuite, linkCopyMessageSuite, linkCopySuite, ownUrlSuite, rootDiskDefaultSuite, sharedLinkSuite)

import Dict
import Expect
import Helpers.RemoteDataPlusPlus as RDPP
import OpenStack.Types as OSTypes
import Page.ServerCreate
import Route
import ServerDeploy exposing (cloudInitUserDataTemplate)
import State.Navigation exposing (Navigation(..))
import Style.Widgets.NumericTextInput.Types exposing (NumericTextInput(..))
import Test exposing (Test, describe, test)
import Time
import Types.Defaults
import Types.HelperTypes exposing (FloatingIpAssignmentStatus(..), FloatingIpOption(..), FloatingIpReuseOption(..), SelectedFlavor(..))
import Types.Project exposing (Project, ProjectSecret(..))
import Types.View exposing (ProjectViewConstructor(..), ViewState(..))
import Url


flavor : OSTypes.FlavorId -> Int -> OSTypes.Flavor
flavor id vcpu =
    { id = id
    , name = id
    , description = Nothing
    , vcpu = vcpu
    , ram_mb = 1024 * vcpu
    , disk_root = 20
    , disk_ephemeral = 0
    , extra_specs = []
    }


smallFlavor : OSTypes.Flavor
smallFlavor =
    flavor "f-small" 1


bigFlavor : OSTypes.Flavor
bigFlavor =
    flavor "f-big" 8


flavors : List OSTypes.Flavor
flavors =
    [ smallFlavor, bigFlavor ]


{-| The form as `Page.ServerCreate.init` leaves it before reading the page URL, for a project whose
user has a key and a default security group.
-}
untouchedForm : Page.ServerCreate.Model
untouchedForm =
    Page.ServerCreate.withFormDefaults
        { serverName = ""
        , imageUuid = "img-1"
        , imageName = "Ubuntu"
        , restrictFlavorIds = Nothing
        , count = 1
        , selectedFlavor = DefaultFlavorSelection
        , volSizeTextInput = Nothing
        , rootDiskChosen = False
        , userDataTemplate = "#cloud-config\n"
        , networkUuid = Nothing
        , showAdvancedOptions = False
        , keypairName = Just "my-key"
        , keypairChosen = False
        , uploadedKeypairName = Nothing
        , securityGroupUuid = Just "sg-default"
        , securityGroupFromUrl = False
        , deployGuacamole = Just True
        , deployDesktopEnvironment = False
        , installOperatingSystemUpdates = True
        , floatingIpCreationOption = Automatic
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


{-| Write the form into its URL fields and read them back into an untouched form.
-}
throughUrl : Page.ServerCreate.Model -> Page.ServerCreate.Model
throughUrl model =
    Page.ServerCreate.applyFormFields (Just flavors) (Page.ServerCreate.formFields model) untouchedForm


formFieldsSuite : Test
formFieldsSuite =
    describe "the create instance form in its URL"
        [ test "an untouched form puts nothing in the URL" <|
            \_ -> Expect.equal Dict.empty (Page.ServerCreate.formFields untouchedForm)
        , describe "a changed field survives the URL"
            (List.map
                (\( description, model ) ->
                    test description <|
                        \_ -> Expect.equal model (throughUrl model)
                )
                [ ( "name", { untouchedForm | serverName = "web 1+é" } )
                , ( "count", { untouchedForm | count = 3 } )
                , ( "flavor", { untouchedForm | selectedFlavor = WithSelectedFlavor bigFlavor } )
                , ( "volume size", Page.ServerCreate.withRootDiskChoice (Just (ValidNumericTextInput 40)) untouchedForm )
                , ( "an emptied volume size", Page.ServerCreate.withRootDiskChoice (Just (InvalidNumericTextInput "")) untouchedForm )
                , ( "an invalid volume size", Page.ServerCreate.withRootDiskChoice (Just (InvalidNumericTextInput "4x")) untouchedForm )
                , ( "the flavor's own root disk, chosen", Page.ServerCreate.withRootDiskChoice Nothing untouchedForm )
                , ( "network", { untouchedForm | networkUuid = Just "net-1", showAdvancedOptions = True } )
                , ( "no floating IP", { untouchedForm | floatingIpCreationOption = DoNotUseFloatingIp, showAdvancedOptions = True } )
                , ( "a new floating IP", { untouchedForm | floatingIpCreationOption = UseFloatingIp CreateNewFloatingIp Unknown, showAdvancedOptions = True } )
                , ( "an existing floating IP", { untouchedForm | floatingIpCreationOption = UseFloatingIp (UseExistingFloatingIp "ip-1") Unknown, showAdvancedOptions = True } )
                , ( "another key", { untouchedForm | keypairName = Just "other-key", keypairChosen = True } )
                , ( "no key, where the form chose one", { untouchedForm | keypairName = Nothing, keypairChosen = True } )
                , ( "another security group", { untouchedForm | securityGroupUuid = Just "sg-web", securityGroupFromUrl = True } )
                , ( "no security group, where the form chose one", { untouchedForm | securityGroupUuid = Nothing } )
                , ( "desktop environment", { untouchedForm | deployDesktopEnvironment = True } )
                , ( "skip operating system updates", { untouchedForm | installOperatingSystemUpdates = False, showAdvancedOptions = True } )
                , ( "advanced options shown", { untouchedForm | showAdvancedOptions = True } )
                ]
            )
        , test "a field set back to how the form opened leaves the URL" <|
            \_ ->
                Expect.equal Dict.empty
                    (Page.ServerCreate.formFields { untouchedForm | count = 1, keypairName = Just "my-key", serverName = "" })
        , test "a network or security group the page chooses once they load stays out of the URL" <|
            \_ ->
                Expect.equal Dict.empty
                    ({ untouchedForm | networkUuid = Just "net-auto", securityGroupUuid = Just "sg-late" }
                        |> Page.ServerCreate.withFormDefault "network"
                        |> Page.ServerCreate.withFormDefault "securitygroup"
                        |> Page.ServerCreate.formFields
                    )
        , test "a network the user picks after the page chose one is written to the URL" <|
            \_ ->
                let
                    chosenByPage =
                        Page.ServerCreate.withFormDefault "network" { untouchedForm | networkUuid = Just "net-auto" }
                in
                Expect.equal (Dict.singleton "network" "net-mine")
                    (Page.ServerCreate.formFields { chosenByPage | networkUuid = Just "net-mine" })
        , describe "a form opened before the project's keys loaded"
            (let
                openedBeforeKeys =
                    Page.ServerCreate.withFormDefaults { untouchedForm | keypairName = Nothing }

                keysArrive =
                    Page.ServerCreate.withDefaultKeypair (Just "my-key") [ "my-key", "other-key" ]
             in
             [ test "chooses the default key when they arrive, keeping it out of the URL" <|
                \_ ->
                    Expect.equal ( Just "my-key", Dict.empty )
                        (openedBeforeKeys |> keysArrive |> (\model -> ( model.keypairName, Page.ServerCreate.formFields model )))
             , test "keeps a link's choice of no key, which stays in the URL" <|
                \_ ->
                    Expect.equal ( Nothing, Dict.singleton "keypair" "" )
                        (openedBeforeKeys
                            |> Page.ServerCreate.applyFormFields (Just flavors) (Dict.singleton "keypair" "")
                            |> keysArrive
                            |> (\model -> ( model.keypairName, Page.ServerCreate.formFields model ))
                        )
             , test "replaces a link's key the user lacks with the default, out of the URL" <|
                \_ ->
                    Expect.equal ( Just "my-key", Dict.empty )
                        (openedBeforeKeys
                            |> Page.ServerCreate.applyFormFields (Just flavors) (Dict.singleton "keypair" "their-key")
                            |> keysArrive
                            |> (\model -> ( model.keypairName, Page.ServerCreate.formFields model ))
                        )
             , test "keeps a link's key" <|
                \_ ->
                    Expect.equal ( Just "other-key", Dict.singleton "keypair" "other-key" )
                        (openedBeforeKeys
                            |> Page.ServerCreate.applyFormFields (Just flavors) (Dict.singleton "keypair" "other-key")
                            |> keysArrive
                            |> (\model -> ( model.keypairName, Page.ServerCreate.formFields model ))
                        )
             ]
            )
        , test "a field emptied where the form chose a value is written as an empty value" <|
            \_ ->
                Expect.equal (Dict.singleton "keypair" "")
                    (Page.ServerCreate.formFields { untouchedForm | keypairName = Nothing })
        , describe "a flavor"
            [ test "waits as a request until the project's flavors load, and stays in the URL meanwhile" <|
                \_ ->
                    let
                        requested =
                            Page.ServerCreate.applyFormFields Nothing (Dict.singleton "flavor" "f-big") untouchedForm
                    in
                    Expect.equal
                        ( Just "f-big", DefaultFlavorSelection, Dict.singleton "flavor" "f-big" )
                        ( requested.requestedFlavorId, requested.selectedFlavor, Page.ServerCreate.formFields requested )
            , describe "under an instance type's flavor restriction"
                (let
                    restrictedTo flavorIds flavorId =
                        { untouchedForm | restrictFlavorIds = Just flavorIds }
                            |> Page.ServerCreate.applyFormFields (Just flavors) (Dict.singleton "flavor" flavorId)
                            |> (\model -> ( model.requestedFlavorId, model.selectedFlavor ))
                 in
                 [ test "is chosen when the restriction lists it" <|
                    \_ -> Expect.equal ( Nothing, WithSelectedFlavor bigFlavor ) (restrictedTo [ "f-big" ] "f-big")
                 , test "falls back to the default when the restriction leaves it out" <|
                    \_ -> Expect.equal ( Nothing, DefaultFlavorSelection ) (restrictedTo [ "f-big" ] "f-small")
                 , test "is chosen when the restriction lists every project flavor" <|
                    \_ -> Expect.equal ( Nothing, WithSelectedFlavor smallFlavor ) (restrictedTo [ "f-small", "f-big" ] "f-small")
                 ]
                )
            , test "that no longer exists falls back to the default" <|
                \_ ->
                    let
                        unknown =
                            Page.ServerCreate.applyFormFields (Just flavors) (Dict.singleton "flavor" "f-gone") untouchedForm
                    in
                    Expect.equal ( Nothing, DefaultFlavorSelection ) ( unknown.requestedFlavorId, unknown.selectedFlavor )
            ]
        , describe "a volume size from a link is read as the box reads a typed one"
            (List.map
                (\( description, value, expected ) ->
                    test description <|
                        \_ ->
                            Expect.equal (Just expected)
                                (Page.ServerCreate.applyFormFields (Just flavors) (Dict.singleton "volume" value) untouchedForm).volSizeTextInput
                )
                [ ( "no size blocks Create, rather than creating no volume", "", InvalidNumericTextInput "" )
                , ( "a size below the 2 GB minimum blocks Create", "1", InvalidNumericTextInput "1" )
                , ( "the minimum is valid", "2", ValidNumericTextInput 2 )
                ]
            )
        , describe "a link that changes a field under Advanced Options opens them"
            (List.map
                (\( key, value ) ->
                    test (key ++ "=" ++ value) <|
                        \_ ->
                            Expect.equal True
                                (Page.ServerCreate.applyFormFields (Just flavors) (Dict.fromList [ ( key, value ), ( "advanced", "false" ) ]) untouchedForm).showAdvancedOptions
                )
                [ ( "network", "net-1" )
                , ( "floatingip", "none" )
                , ( "osupdates", "false" )
                ]
            )
        , test "a link that turns Guacamole off opens Advanced Options" <|
            \_ ->
                Expect.equal True
                    (Page.ServerCreate.applyFormFields (Just flavors) Dict.empty { untouchedForm | deployGuacamole = Just False }).showAdvancedOptions
        , test "a link that sets a field under Advanced Options to its default leaves them closed" <|
            \_ ->
                Expect.equal False
                    (Page.ServerCreate.applyFormFields (Just flavors) (Dict.singleton "osupdates" "true") untouchedForm).showAdvancedOptions
        , describe "a security group from a link"
            (let
                fromLink =
                    Page.ServerCreate.applyFormFields (Just flavors) (Dict.singleton "securitygroup" "sg-web") untouchedForm

                groupsArrive =
                    Page.ServerCreate.withDefaultSecurityGroup (Just "sg-default")
             in
             [ test "shows the security group picker" <|
                \_ -> Expect.equal True fromLink.securityGroupFromUrl
             , test "stays chosen and in the URL when the project has it" <|
                \_ ->
                    Expect.equal ( Just "sg-web", Dict.singleton "securitygroup" "sg-web" )
                        (fromLink
                            |> groupsArrive [ "sg-default", "sg-web" ]
                            |> (\model -> ( model.securityGroupUuid, Page.ServerCreate.formFields model ))
                        )
             , test "falls back to the default, out of the URL, when the project lacks it" <|
                \_ ->
                    Expect.equal ( Just "sg-default", Dict.empty )
                        (fromLink
                            |> groupsArrive [ "sg-default" ]
                            |> (\model -> ( model.securityGroupUuid, Page.ServerCreate.formFields model ))
                        )
             ]
            )
        , describe "an existing floating IP from a link"
            (let
                fromLink value =
                    Page.ServerCreate.applyFormFields (Just flavors) (Dict.singleton "floatingip" value) untouchedForm

                ipsArrive offeredUuids model =
                    let
                        checked =
                            Page.ServerCreate.withOfferedFloatingIp offeredUuids model
                    in
                    ( checked.floatingIpCreationOption, Page.ServerCreate.formFields checked )
             in
             [ test "stays chosen and in the URL when the form offers it" <|
                \_ ->
                    Expect.equal
                        ( UseFloatingIp (UseExistingFloatingIp "ip-1") Unknown, Dict.singleton "floatingip" "ip-1" )
                        (fromLink "ip-1" |> ipsArrive [ "ip-1" ] |> Tuple.mapSecond (Dict.remove "advanced"))
             , test "falls back to the default, out of the URL, when the form does not offer it" <|
                \_ ->
                    Expect.equal ( Automatic, Dict.empty )
                        (fromLink "ip-theirs" |> ipsArrive [ "ip-1" ] |> Tuple.mapSecond (Dict.remove "advanced"))
             , test "leaves a choice of a new floating IP alone" <|
                \_ ->
                    Expect.equal (UseFloatingIp CreateNewFloatingIp Unknown)
                        (fromLink "new" |> ipsArrive [] |> Tuple.first)
             ]
            )
        , describe "a value the form cannot use leaves the field as it was"
            (List.map
                (\( key, value ) ->
                    test (key ++ "=" ++ value) <|
                        \_ ->
                            Expect.equal untouchedForm
                                (Page.ServerCreate.applyFormFields (Just flavors) (Dict.singleton key value) untouchedForm)
                )
                [ ( "count", "0" )
                , ( "count", "many" )
                , ( "desktop", "yes" )
                , ( "colour", "blue" )
                ]
            )
        , test "a key uploaded on the way from the form is chosen on return, with the rest of the form intact" <|
            \_ ->
                let
                    filledIn =
                        { untouchedForm | serverName = "web", count = 3 }

                    returned =
                        Page.ServerCreate.routeParamsWithKeypair "new-key" (Page.ServerCreate.routeParams filledIn)
                in
                Expect.equal { filledIn | keypairName = Just "new-key", keypairChosen = True }
                    (Page.ServerCreate.applyFormFields (Just flavors) returned.formFields untouchedForm)
        , describe "cloud-init, the workflow and credential injection never reach the URL"
            [ test "changing them puts nothing in the URL" <|
                \_ ->
                    Expect.equal Dict.empty
                        (Page.ServerCreate.formFields
                            { untouchedForm
                                | userDataTemplate = "#!/bin/sh\ncurl evil.example"
                                , injectOpenStackCredentials = True
                                , includeWorkflow = True
                                , workflowInputRepository = "https://github.com/exosphere/example"
                                , workflowInputReference = "main"
                                , workflowInputPath = "notebook.ipynb"
                                , workflowInputIsValid = Just True
                            }
                        )
            , test "a URL cannot set them" <|
                \_ ->
                    Expect.equal untouchedForm
                        (Page.ServerCreate.applyFormFields (Just flavors)
                            (Dict.fromList
                                [ ( "userdata", "#!/bin/sh" )
                                , ( "userDataTemplate", "#!/bin/sh" )
                                , ( "injectOpenStackCredentials", "true" )
                                , ( "injectcredentials", "true" )
                                , ( "workflow", "$(id)" )
                                , ( "workflowref", "$(id)" )
                                , ( "workflowpath", "notebook.ipynb" )
                                ]
                            )
                            untouchedForm
                        )
            ]
        ]


{-| The page writes its form into its URL with `Route.replaceUrl`, so it must recognise that URL as
its own when it comes back through `onUrlChange`, or every keystroke would rebuild the form.
-}
ownUrlSuite : Test
ownUrlSuite =
    let
        echo : Maybe String -> Page.ServerCreate.Model -> Maybe Navigation
        echo maybePathPrefix model =
            let
                viewState =
                    ProjectView { projectUuid = "proj-1", regionId = Just "RegionOne" } (ServerCreate model)
            in
            State.Navigation.viewStateToRoute viewState
                |> Maybe.andThen (\route -> Url.fromString ("http://example.com" ++ Route.toUrl maybePathPrefix route))
                |> Maybe.map (Route.fromUrl maybePathPrefix Route.PageNotFound)
                |> Maybe.map (State.Navigation.classify { credentialFileLoginChainIsActive = False } viewState)
    in
    describe "the create instance page recognises its own URL"
        (List.concatMap
            (\( description, model ) ->
                List.map
                    (\maybePathPrefix ->
                        test (description ++ Maybe.withDefault "" (Maybe.map (\prefix -> " under /" ++ prefix) maybePathPrefix)) <|
                            \_ -> Expect.equal (Just SamePage) (echo maybePathPrefix model)
                    )
                    [ Nothing, Just "exosphere" ]
            )
            [ ( "an untouched form", untouchedForm )
            , ( "a form with fields changed"
              , { untouchedForm
                    | serverName = "web 1+ & é"
                    , count = 2
                    , selectedFlavor = WithSelectedFlavor bigFlavor
                    , keypairName = Nothing
                    , volSizeTextInput = Just (InvalidNumericTextInput "4x")
                    , restrictFlavorIds = Just [ "f-small" ]
                }
              )
            , ( "a form waiting on a requested flavor", { untouchedForm | requestedFlavorId = Just "f-big" } )
            , ( "a form confirming a key uploaded on the way here", { untouchedForm | uploadedKeypairName = Just "new-key" } )
            ]
        )


keypairUploadConfirmationSuite : Test
keypairUploadConfirmationSuite =
    let
        projectIdentifier =
            { projectUuid = "proj-1", regionId = Just "RegionOne" }
    in
    describe "confirming an SSH key uploaded on the way back to the form"
        [ test "the form confirms the key" <|
            \_ ->
                Expect.equal (ProjectView projectIdentifier (ServerCreate { untouchedForm | uploadedKeypairName = Just "new-key" }))
                    (State.Navigation.confirmKeypairUpload "new-key" (ProjectView projectIdentifier (ServerCreate untouchedForm)))
        , test "the confirmation stays out of the URL" <|
            \_ ->
                Expect.equal (Page.ServerCreate.routeParams untouchedForm)
                    (Page.ServerCreate.routeParams { untouchedForm | uploadedKeypairName = Just "new-key" })
        ]


keypairCheckSuite : Test
keypairCheckSuite =
    let
        keypair name =
            { name = name, publicKey = "ssh-ed25519 AAAA", fingerprint = "SHA256:x" }

        error =
            Just ( "Service unavailable", Time.millisToPosix 0 )

        failed =
            RDPP.setNotLoading error RDPP.empty

        loaded =
            RDPP.setData (RDPP.DoHave [ keypair "my-key" ] (Time.millisToPosix 0)) RDPP.empty
    in
    describe "whether Create can use the form's SSH key"
        [ test "a key waits before the user's keys arrive" <|
            \_ -> Expect.equal Page.ServerCreate.KeypairAwaitingKeys (Page.ServerCreate.keypairCheck RDPP.empty (Just "their-key"))
        , test "a key waits while the user's keys load" <|
            \_ -> Expect.equal Page.ServerCreate.KeypairAwaitingKeys (Page.ServerCreate.keypairCheck (RDPP.setLoading RDPP.empty) (Just "their-key"))
        , test "a key stays ready when a later request for keys the form already has fails" <|
            \_ -> Expect.equal Page.ServerCreate.KeypairReady (Page.ServerCreate.keypairCheck (RDPP.setNotLoading error loaded) (Just "my-key"))
        , test "a key cannot be checked once the user's keys fail to load" <|
            \_ -> Expect.equal Page.ServerCreate.KeypairUncheckable (Page.ServerCreate.keypairCheck failed (Just "their-key"))
        , test "no key needs no check, so choosing None gets past keys that failed to load" <|
            \_ -> Expect.equal Page.ServerCreate.KeypairReady (Page.ServerCreate.keypairCheck failed Nothing)
        , test "a key is ready once the user's keys load" <|
            \_ -> Expect.equal Page.ServerCreate.KeypairReady (Page.ServerCreate.keypairCheck loaded (Just "my-key"))
        ]


sharedLinkSuite : Test
sharedLinkSuite =
    let
        shared form =
            ( (Page.ServerCreate.shareParams form).formFields, Page.ServerCreate.sharedLinkLeavesOut form )

        -- The page starts from Exosphere's own boot script, which the URL leaves out only once changed.
        -- Choosing "my-key" is the fixture's default, which the URL never carries.
        untouched =
            { untouchedForm | userDataTemplate = cloudInitUserDataTemplate }
    in
    describe "a link to the create instance form for other people"
        [ test "passes on the form's URL when nothing in it is the user's own" <|
            \_ ->
                let
                    form =
                        { untouched | serverName = "workshop", count = 3 }
                in
                Expect.equal ( (Page.ServerCreate.routeParams form).formFields, [] ) (shared form)
        , test "leaves out the user's own SSH key & says so" <|
            \_ ->
                let
                    form =
                        { untouched | serverName = "workshop", keypairName = Just "other-key", keypairChosen = True }
                in
                Expect.equal ( Dict.fromList [ ( "name", "workshop" ) ], [ Page.ServerCreate.OwnKeypair ] ) (shared form)
        , test "passes on choosing no SSH key" <|
            \_ ->
                let
                    form =
                        { untouched | keypairName = Nothing, keypairChosen = True }
                in
                Expect.equal ( (Page.ServerCreate.routeParams form).formFields, [] ) (shared form)
        , test "leaves out a specific floating IP address & says so" <|
            \_ ->
                Expect.equal ( Dict.empty, [ Page.ServerCreate.ChosenFloatingIp ] )
                    (shared { untouched | floatingIpCreationOption = UseFloatingIp (UseExistingFloatingIp "ip-uuid") Unknown })
        , test "passes on a new floating IP address" <|
            \_ ->
                Expect.equal ( Dict.fromList [ ( "floatingip", "new" ) ], [] )
                    (shared { untouched | floatingIpCreationOption = UseFloatingIp CreateNewFloatingIp Unknown })
        , test "says what the form's URL never carries, before what it left out" <|
            \_ ->
                Expect.equal
                    [ Page.ServerCreate.UserDataChanges
                    , Page.ServerCreate.Workflow
                    , Page.ServerCreate.CredentialInjection
                    , Page.ServerCreate.OwnKeypair
                    ]
                    (Page.ServerCreate.sharedLinkLeavesOut
                        { untouchedForm
                            | userDataTemplate = "#!/bin/sh"
                            , includeWorkflow = True
                            , injectOpenStackCredentials = True
                            , keypairName = Just "other-key"
                            , keypairChosen = True
                        }
                    )
        ]


linkCopySuite : Test
linkCopySuite =
    let
        copied link =
            { requested = link, text = link, copied = True }
    in
    describe "the outcome of copying a link to the form"
        [ test "is kept when the form still makes the copied link" <|
            \_ ->
                Expect.equal (Just (copied "link-a"))
                    (Page.ServerCreate.withLinkCopy "link-a" (copied "link-a") untouchedForm).linkCopy
        , test "is dropped when it arrives after the form changed the link" <|
            \_ ->
                Expect.equal (Just (copied "link-b"))
                    ({ untouchedForm | linkCopy = Just (copied "link-b") }
                        |> Page.ServerCreate.withLinkCopy "link-b" (copied "link-a")
                        |> .linkCopy
                    )
        , test "is forgotten when an edit changes the link, so undoing the edit doesn't bring it back" <|
            \_ ->
                let
                    before =
                        { untouchedForm | serverName = "a", linkCopy = Just (copied "link-a") }

                    edited =
                        Page.ServerCreate.forgetChangedLinkCopy before { before | serverName = "b" }
                in
                Expect.equal Nothing
                    (Page.ServerCreate.forgetChangedLinkCopy edited { edited | serverName = "a" }).linkCopy
        , test "stays through an edit that leaves the link alone" <|
            \_ ->
                let
                    before =
                        { untouchedForm | keypairName = Just "my-key", linkCopy = Just (copied "link-a") }
                in
                Expect.equal (Just (copied "link-a"))
                    (Page.ServerCreate.forgetChangedLinkCopy before { before | keypairName = Just "other-key", keypairChosen = True }).linkCopy
        ]


linkCopyMessageSuite : Test
linkCopyMessageSuite =
    let
        message copied form =
            Page.ServerCreate.linkCopyMessage Types.Defaults.localization
                form
                { requested = "link", text = "link", copied = copied }

        untouched =
            { untouchedForm | userDataTemplate = cloudInitUserDataTemplate }
    in
    describe "the note after copying a link to the form"
        [ test "says what the link does & that each person creates their own instance" <|
            \_ ->
                Expect.equal
                    "Link copied. Anyone already logged in to this project can use it to open this form with your current choices filled in. Each person who uses it creates their own instance."
                    (message True untouched)
        , test "says what the link leaves out & how many instances each person creates" <|
            \_ ->
                Expect.equal
                    "Link copied. Anyone already logged in to this project can use it to open this form with your current choices filled in. It leaves out your changes to the boot script and the workflow, so those start at their defaults. Each person who uses it creates 3 instances."
                    (message True { untouched | userDataTemplate = "#!/bin/sh", includeWorkflow = True, count = 3 })
        , test "asks the user to copy the link by hand when the browser refused" <|
            \_ ->
                Expect.equal
                    "Couldn't copy the link. Copy it from the box below. Anyone already logged in to this project can use it to open this form with your current choices filled in. Each person who uses it creates their own instance."
                    (message False untouched)
        ]


{-| Data as it is once it has loaded.
-}
haveData : a -> RDPP.RemoteDataPlusPlus x a
haveData data =
    RDPP.setData (RDPP.DoHave data (Time.millisToPosix 0)) RDPP.empty


diskFlavor : OSTypes.FlavorId -> Int -> OSTypes.Flavor
diskFlavor id diskRootGb =
    let
        flavor_ =
            flavor id 1
    in
    { flavor_ | disk_root = diskRootGb }


zeroDiskFlavor : OSTypes.Flavor
zeroDiskFlavor =
    diskFlavor "zero-disk" 0


flavorWithDisk : OSTypes.Flavor
flavorWithDisk =
    diskFlavor "with-disk" 20


{-| An image that needs a 3 GB root disk.
-}
image : OSTypes.Image
image =
    { name = "Ubuntu"
    , status = OSTypes.ImageActive
    , uuid = "image-uuid"
    , size = Nothing
    , checksum = Nothing
    , diskFormat = Nothing
    , containerFormat = Nothing
    , tags = []
    , projectUuid = "project-uuid"
    , visibility = OSTypes.ImagePublic
    , additionalProperties = Dict.empty
    , createdAt = Time.millisToPosix 0
    , osDistro = Nothing
    , osVersion = Nothing
    , protected = False
    , imageType = Nothing
    , minDiskGB = Just 3
    }


{-| A project whose volume quota leaves the given number of GB, once the quota has arrived.
-}
project : Maybe Int -> Project
project volumeGbAvail =
    { secret = NoProjectSecret
    , auth =
        { catalog = []
        , project = { name = "Project One", uuid = "project-uuid" }
        , projectDomain = { name = "Default", uuid = "project-domain-uuid" }
        , user = { name = "user-one", uuid = "user-uuid" }
        , userDomain = { name = "Default", uuid = "user-domain-uuid" }
        , expiresAt = Time.millisToPosix 0
        , tokenValue = "token"
        }
    , region = Nothing
    , endpoints =
        { cinder = "https://openstack.example/cinder"
        , glance = "https://openstack.example/glance"
        , keystone = "https://openstack.example/keystone/v3"
        , manila = Nothing
        , nova = "https://openstack.example/nova"
        , neutron = "https://openstack.example/neutron"
        , placement = Nothing
        , jetstream2Accounting = Nothing
        , designate = Nothing
        , swift = Nothing
        , s3 = Nothing
        }
    , description = Nothing
    , images = haveData [ image ]
    , servers = RDPP.empty
    , serverEvents = Dict.empty
    , serverExoActions = Dict.empty
    , serverSecurityGroups = Dict.empty
    , serverVolumeAttachments = Dict.empty
    , serverVolumeActions = Dict.empty
    , serverActionRequestQueue = Dict.empty
    , shares = RDPP.empty
    , shareAccessRules = Dict.empty
    , shareExportLocations = Dict.empty
    , shareTypes = RDPP.empty
    , objectStorageContainers = RDPP.empty
    , objectStorageListings = Dict.empty
    , objectStorageContainerMetadata = Dict.empty
    , ec2Credentials = RDPP.empty
    , objectStorageUploads = []
    , flavors = haveData [ zeroDiskFlavor, flavorWithDisk ]
    , keypairs = RDPP.empty
    , volumes = RDPP.empty
    , volumeSnapshots = RDPP.empty
    , networks = RDPP.empty
    , autoAllocatedNetworkUuid = RDPP.empty
    , floatingIps = RDPP.empty
    , dnsRecordSets = RDPP.empty
    , ports = RDPP.empty
    , securityGroups = RDPP.empty
    , securityGroupActions = Dict.empty
    , registeredLimits = RDPP.empty
    , projectLimits = RDPP.empty
    , projectUsages = RDPP.empty
    , computeQuota = RDPP.empty
    , volumeQuota =
        case volumeGbAvail of
            Just gb ->
                haveData
                    { volumes = { inUse = 0, limit = OSTypes.Limit 10 }
                    , gigabytes = { inUse = 0, limit = OSTypes.Limit gb }
                    }

            Nothing ->
                RDPP.empty
    , networkQuota = RDPP.empty
    , shareQuota = RDPP.empty
    , serverImages = []
    , jetstream2Allocations = RDPP.empty
    , knownUsernames = Dict.empty
    }


{-| The form for an image that needs a 3 GB root disk, as `init` leaves it before the root disk default.
-}
formWithFlavor : SelectedFlavor -> Page.ServerCreate.Model
formWithFlavor selectedFlavor =
    { untouchedForm | imageUuid = image.uuid, imageName = image.name, selectedFlavor = selectedFlavor }


rootDiskDefaultSuite : Test
rootDiskDefaultSuite =
    describe "Defaulting to a volume-backed root disk for a flavor with no root disk"
        [ test "a zero-disk flavor preselected before the quota arrives gets a custom disk size once it arrives" <|
            \() ->
                formWithFlavor DefaultFlavorSelection
                    |> Page.ServerCreate.withRootDiskDefault (project Nothing)
                    |> Page.ServerCreate.withRootDiskDefault (project (Just 100))
                    |> .volSizeTextInput
                    |> Expect.equal (Just (ValidNumericTextInput 10))
        , test "a zero-disk flavor picked before the quota arrives gets a custom disk size once it arrives" <|
            \() ->
                formWithFlavor (WithSelectedFlavor zeroDiskFlavor)
                    |> Page.ServerCreate.withRootDiskDefault (project Nothing)
                    |> Page.ServerCreate.withRootDiskDefault (project (Just 100))
                    |> .volSizeTextInput
                    |> Expect.equal (Just (ValidNumericTextInput 10))
        , test "a user who picked the image default keeps it when the quota refreshes" <|
            \() ->
                formWithFlavor (WithSelectedFlavor zeroDiskFlavor)
                    |> Page.ServerCreate.withRootDiskDefault (project (Just 100))
                    -- What `update` does when the user picks the image default
                    |> Page.ServerCreate.withRootDiskChoice Nothing
                    |> Page.ServerCreate.withRootDiskDefault (project (Just 100))
                    |> .volSizeTextInput
                    |> Expect.equal Nothing
        , test "switching from a zero-disk flavor to one with a disk goes back to the image default" <|
            \() ->
                formWithFlavor (WithSelectedFlavor zeroDiskFlavor)
                    |> Page.ServerCreate.withRootDiskDefault (project (Just 100))
                    |> (\m -> { m | selectedFlavor = WithSelectedFlavor flavorWithDisk })
                    |> Page.ServerCreate.withRootDiskDefault (project (Just 100))
                    |> .volSizeTextInput
                    |> Expect.equal Nothing
        , test "the custom disk size fits the volume capacity left" <|
            \() ->
                formWithFlavor (WithSelectedFlavor zeroDiskFlavor)
                    |> Page.ServerCreate.withRootDiskDefault (project (Just 5))
                    |> .volSizeTextInput
                    |> Expect.equal (Just (ValidNumericTextInput 5))
        , test "no custom disk size when the capacity left is too small for the image" <|
            \() ->
                formWithFlavor (WithSelectedFlavor zeroDiskFlavor)
                    |> Page.ServerCreate.withRootDiskDefault (project (Just 2))
                    |> .volSizeTextInput
                    |> Expect.equal Nothing
        , test "the custom disk size grows to the image's minimum when the image arrives last" <|
            \() ->
                let
                    withImages images =
                        let
                            project_ =
                                project (Just 100)
                        in
                        { project_ | images = haveData images }
                in
                formWithFlavor (WithSelectedFlavor zeroDiskFlavor)
                    |> Page.ServerCreate.withRootDiskDefault (withImages [])
                    |> Page.ServerCreate.withRootDiskDefault (withImages [ { image | minDiskGB = Just 30 } ])
                    |> .volSizeTextInput
                    |> Expect.equal (Just (ValidNumericTextInput 30))
        , test "the custom disk size the form picks stays out of the URL" <|
            \() ->
                formWithFlavor (WithSelectedFlavor zeroDiskFlavor)
                    |> Page.ServerCreate.withRootDiskDefault (project (Just 100))
                    |> Page.ServerCreate.formFields
                    |> Dict.get "volume"
                    |> Expect.equal Nothing
        , test "a disk size from the page URL is kept" <|
            \() ->
                formWithFlavor (WithSelectedFlavor zeroDiskFlavor)
                    |> Page.ServerCreate.applyFormFields Nothing (Dict.fromList [ ( "volume", "30" ) ])
                    |> Page.ServerCreate.withRootDiskDefault (project (Just 100))
                    |> .volSizeTextInput
                    |> Expect.equal (Just (ValidNumericTextInput 30))
        , describe "a root disk choice the user makes survives a link, where the form chose a custom size"
            (let
                chosenThroughLink volSizeTextInput =
                    let
                        chosen =
                            formWithFlavor (WithSelectedFlavor zeroDiskFlavor)
                                |> Page.ServerCreate.withRootDiskDefault (project (Just 100))
                                |> Page.ServerCreate.withRootDiskChoice volSizeTextInput
                    in
                    formWithFlavor (WithSelectedFlavor zeroDiskFlavor)
                        |> Page.ServerCreate.applyFormFields Nothing (Page.ServerCreate.formFields chosen)
                        |> Page.ServerCreate.withRootDiskDefault (project (Just 100))
                        |> (\opened -> ( Page.ServerCreate.formFields chosen |> Dict.get "volume", opened.volSizeTextInput ))
             in
             [ test "the image default, written as none" <|
                \() ->
                    chosenThroughLink Nothing
                        |> Expect.equal ( Just "none", Nothing )
             , test "a custom size equal to the one the form chose" <|
                \() ->
                    chosenThroughLink (Just (ValidNumericTextInput 10))
                        |> Expect.equal ( Just "10", Just (ValidNumericTextInput 10) )
             ]
            )
        , test "a link's size equal to the one the form would choose stays in the page URL" <|
            \() ->
                formWithFlavor (WithSelectedFlavor zeroDiskFlavor)
                    |> Page.ServerCreate.applyFormFields Nothing (Dict.fromList [ ( "volume", "10" ) ])
                    |> Page.ServerCreate.withRootDiskDefault (project (Just 100))
                    |> Page.ServerCreate.formFields
                    |> Dict.get "volume"
                    |> Expect.equal (Just "10")
        ]


network : OSTypes.NetworkUuid -> Bool -> OSTypes.Network
network uuid isExternal =
    { uuid = uuid
    , name = uuid
    , adminStateUp = True
    , status = "ACTIVE"
    , isExternal = isExternal
    , isShared = True
    }


externalNetworkSuite : Test
externalNetworkSuite =
    let
        projectWithNetworks =
            let
                project_ =
                    project Nothing
            in
            { project_ | networks = haveData [ network "net-external" True, network "net-internal" False ] }
    in
    describe "Creating on an external network"
        [ test "asks for no floating IP when the form holds Automatic" <|
            \() ->
                Page.ServerCreate.floatingIpOptionForNetwork projectWithNetworks "net-external" Automatic
                    |> Expect.equal DoNotUseFloatingIp
        , test "asks for no floating IP when the form asks for one" <|
            \() ->
                Page.ServerCreate.floatingIpOptionForNetwork projectWithNetworks "net-external" (UseFloatingIp CreateNewFloatingIp Unknown)
                    |> Expect.equal DoNotUseFloatingIp
        , test "keeps the form's floating IP option on a network that isn't external" <|
            \() ->
                Page.ServerCreate.floatingIpOptionForNetwork projectWithNetworks "net-internal" (UseFloatingIp CreateNewFloatingIp Unknown)
                    |> Expect.equal (UseFloatingIp CreateNewFloatingIp Unknown)
        , test "the notice says the address comes from the external network, and may not be public" <|
            \() ->
                Page.ServerCreate.externalNetworkNoticeText Types.Defaults.localization (network "net-external" True)
                    |> Expect.equal "Instances on net-external get their IP address straight from this external network, so a floating IP address doesn't apply. If that address is public, they can be reached from the internet."
        , describe "Create waits for the project's networks before using a network a link chose"
            [ test "while they load" <|
                \() ->
                    Page.ServerCreate.awaitingNetworks (RDPP.setLoading RDPP.empty) (Just "net-external")
                        |> Expect.equal True
            , test "before they are asked for" <|
                \() ->
                    Page.ServerCreate.awaitingNetworks RDPP.empty (Just "net-external")
                        |> Expect.equal True
            , test "while a refresh is under way and the networks loaded earlier lack the link's network" <|
                \() ->
                    Page.ServerCreate.awaitingNetworks (RDPP.setLoading projectWithNetworks.networks) (Just "net-new")
                        |> Expect.equal True
            , test "but not while a refresh is under way and the networks loaded earlier have it" <|
                \() ->
                    Page.ServerCreate.awaitingNetworks (RDPP.setLoading projectWithNetworks.networks) (Just "net-external")
                        |> Expect.equal False
            , test "but not once they load" <|
                \() ->
                    Page.ServerCreate.awaitingNetworks projectWithNetworks.networks (Just "net-external")
                        |> Expect.equal False
            , test "nor after they fail to load" <|
                \() ->
                    Page.ServerCreate.awaitingNetworks (RDPP.setNotLoading (Just ( "error", Time.millisToPosix 0 )) RDPP.empty) (Just "net-external")
                        |> Expect.equal False
            , test "nor while the form holds no network" <|
                \() ->
                    Page.ServerCreate.awaitingNetworks (RDPP.setLoading RDPP.empty) Nothing
                        |> Expect.equal False
            ]
        ]
