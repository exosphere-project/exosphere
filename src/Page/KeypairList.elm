module Page.KeypairList exposing (Model, Msg(..), init, update, view)

import Element
import Element.Font as Font
import Element.Input
import FeatherIcons as Icons
import Helpers.GetterSetters as GetterSetters
import Helpers.RemoteDataPlusPlus as RDPP
import Helpers.ResourceList exposing (listItemColumnAttribs)
import Helpers.String
import Html.Attributes
import OpenStack.Types as OSTypes
import Page.QuotaUsage
import Route
import Set
import Style.Helpers as SH
import Style.Widgets.CopyableText exposing (copyableText, copyableTextAccessory)
import Style.Widgets.DataList as DataList
import Style.Widgets.Icon exposing (featherIcon)
import Style.Widgets.Spacer exposing (spacer)
import Style.Widgets.Text as Text
import Types.Project exposing (Project)
import Types.SharedMsg as SharedMsg
import View.Helpers as VH
import View.Types
import Widget


type alias Model =
    { showHeading : Bool
    , expandedPublicKeys : Set.Set OSTypes.KeypairIdentifier
    , dataListModel : DataList.Model
    }


type Msg
    = GotExpandPublicKey OSTypes.KeypairIdentifier Bool
    | GotDeleteConfirm OSTypes.KeypairIdentifier
    | DataListMsg DataList.Msg
    | SharedMsg SharedMsg.SharedMsg
    | NoOp


init : Bool -> Model
init showHeading =
    Model showHeading
        Set.empty
        (DataList.init <| DataList.getDefaultFilterOptions [])


update : Msg -> Project -> Model -> ( Model, Cmd Msg, SharedMsg.SharedMsg )
update msg project model =
    case msg of
        GotExpandPublicKey keypairId expanded ->
            ( { model
                | expandedPublicKeys =
                    if expanded then
                        Set.insert keypairId model.expandedPublicKeys

                    else
                        Set.remove keypairId model.expandedPublicKeys
              }
            , Cmd.none
            , SharedMsg.NoOp
            )

        GotDeleteConfirm keypairId ->
            ( model
            , Cmd.none
            , SharedMsg.ProjectMsg (GetterSetters.projectIdentifier project) <| SharedMsg.RequestDeleteKeypair keypairId
            )

        DataListMsg dataListMsg ->
            ( { model
                | dataListModel =
                    DataList.update dataListMsg model.dataListModel
              }
            , Cmd.none
            , SharedMsg.NoOp
            )

        SharedMsg sharedMsg ->
            ( model, Cmd.none, sharedMsg )

        NoOp ->
            ( model, Cmd.none, SharedMsg.NoOp )


view : View.Types.Context -> Project -> Model -> Element.Element Msg
view context project model =
    let
        renderKeypairs : List OSTypes.Keypair -> Element.Element Msg
        renderKeypairs keypairs =
            if List.isEmpty keypairs then
                Element.column
                    [ Element.spacing spacer.px12 ]
                    [ Element.text <|
                        String.join " "
                            [ "You don't have any"
                            , context.localization.pkiPublicKeyForSsh
                                |> Helpers.String.pluralize
                            , "yet, go upload one!"
                            ]
                    , let
                        text =
                            String.concat [ "Upload a new ", context.localization.pkiPublicKeyForSsh ]
                      in
                      Element.link []
                        { url =
                            Route.toUrl context.urlPathPrefix <|
                                Route.ProjectRoute (GetterSetters.projectIdentifier project) <|
                                    Route.KeypairCreate Nothing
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
                    ]

            else
                DataList.view
                    context.localization.pkiPublicKeyForSsh
                    model.dataListModel
                    DataListMsg
                    context
                    []
                    (keypairView model context project)
                    (keypairRecords keypairs)
                    [ deletionAction context project ]
                    Nothing
                    Nothing

        keypairsUsedCount =
            project.keypairs
                |> RDPP.withDefault []
                |> List.length
    in
    Element.column
        (VH.contentContainer ++ [ Element.spacing spacer.px32 ])
        [ if model.showHeading then
            Text.heading context.palette
                []
                (featherIcon [] Icons.key)
                (context.localization.pkiPublicKeyForSsh
                    |> Helpers.String.pluralize
                    |> Helpers.String.toTitleCase
                )

          else
            Element.none
        , Page.QuotaUsage.view context Page.QuotaUsage.Full (Page.QuotaUsage.Keypair project.computeQuota keypairsUsedCount)
        , VH.renderRDPP
            context
            project.keypairs
            (Helpers.String.pluralize context.localization.pkiPublicKeyForSsh)
            renderKeypairs
        ]


type alias KeypairRecord =
    DataList.DataRecord { keypair : OSTypes.Keypair }


pseudoUuid : OSTypes.Keypair -> String
pseudoUuid keypair =
    [ keypair.name, keypair.fingerprint ]
        |> String.join "::"


keypairRecords : List OSTypes.Keypair -> List KeypairRecord
keypairRecords keypairs =
    List.map
        (\keypair ->
            { id = pseudoUuid keypair
            , selectable = True
            , keypair = keypair
            }
        )
        keypairs


deletionAction :
    View.Types.Context
    -> Project
    -> Set.Set String
    -> Element.Element Msg
deletionAction context project pseudoUuids =
    VH.deleteBulkResourcePopconfirm
        context
        project
        (SharedMsg << SharedMsg.TogglePopover)
        { count = Set.size pseudoUuids, word = context.localization.pkiPublicKeyForSsh }
        "keypairListDeletePopconfirm"
        (Just <|
            SharedMsg <|
                (pseudoUuids
                    |> Set.toList
                    |> List.filterMap
                        (\uuid ->
                            case String.split "::" uuid of
                                [ name, fingerprint ] ->
                                    Just ( name, fingerprint )

                                _ ->
                                    Nothing
                        )
                    |> List.map
                        (\keypairId ->
                            SharedMsg.ProjectMsg
                                (GetterSetters.projectIdentifier project)
                                (SharedMsg.RequestDeleteKeypair keypairId)
                        )
                    |> SharedMsg.Batch
                )
        )
        (Just NoOp)


keypairView : Model -> View.Types.Context -> Project -> KeypairRecord -> Element.Element Msg
keypairView model context project keypairRecord =
    let
        keypairId =
            ( keypairRecord.keypair.name, keypairRecord.keypair.fingerprint )

        deleteKeypairBtnWithPopconfirm =
            VH.deleteResourcePopconfirm
                context
                project
                (SharedMsg << SharedMsg.TogglePopover)
                { uuid = pseudoUuid keypairRecord.keypair, word = context.localization.pkiPublicKeyForSsh }
                "keypairListDeletePopconfirm"
                (Just <| GotDeleteConfirm keypairId)
                (Just NoOp)

        ( publicKeyLabelStyle, publicKeyValue ) =
            if Set.member keypairId model.expandedPublicKeys then
                ( Element.alignTop
                , Element.row [ Element.width Element.fill ]
                    [ Element.el [ Element.width Element.fill ]
                        (copyableText
                            context.palette
                            [ Html.Attributes.style "word-break" "break-all"
                                |> Element.htmlAttribute
                            , Text.fontFamily Text.Mono
                            ]
                            keypairRecord.keypair.publicKey
                        )
                    , Element.Input.button
                        [ Element.alignBottom
                        , Element.alignRight
                        ]
                        { label =
                            Element.el
                                [ Text.fontSize Text.Small
                                , Font.color <| SH.toElementColor context.palette.primary
                                ]
                                (Element.text "(show less)")
                        , onPress =
                            Just <|
                                GotExpandPublicKey keypairId False
                        }
                    ]
                )

            else
                ( Element.centerY
                , Element.row [ Element.width Element.fill ]
                    [ Element.el
                        [ -- FIXME: this should come dynamically as the space left after putting "show more"
                          Element.width <| Element.px 580
                        , Element.htmlAttribute <| Html.Attributes.style "min-width" "0"
                        , (copyableTextAccessory context.palette keypairRecord.keypair.publicKey).id
                        , Text.fontFamily Text.Mono
                        ]
                        (VH.ellipsizedText keypairRecord.keypair.publicKey)
                    , (copyableTextAccessory context.palette keypairRecord.keypair.publicKey).accessory
                    , Element.Input.button [ Element.alignRight, Element.width Element.shrink ]
                        { label =
                            Element.el
                                [ Text.fontSize Text.Small
                                , Font.color <| SH.toElementColor context.palette.primary
                                ]
                                (Element.text "(show more)")
                        , onPress =
                            Just <|
                                GotExpandPublicKey keypairId True
                        }
                    ]
                )
    in
    Element.column (listItemColumnAttribs context.palette ++ [ Element.spacing spacer.px16 ])
        [ Element.row [ Element.width Element.fill ]
            [ Element.el
                (Text.typographyAttrs Text.Emphasized ++ [ Font.color (SH.toElementColor context.palette.neutral.text.default) ])
                (Element.text keypairRecord.keypair.name)
            , Element.el [ Element.alignRight ] deleteKeypairBtnWithPopconfirm
            ]
        , Element.row []
            [ Element.el
                [ Element.width <| Element.minimum 120 Element.shrink ]
                (Element.text "Fingerprint:")
            , Element.el []
                (Style.Widgets.CopyableText.copyableText
                    context.palette
                    [ Text.fontFamily Text.Mono ]
                    keypairRecord.keypair.fingerprint
                )
            ]
        , Element.row
            [ Element.width Element.fill
            ]
            [ Element.el
                [ Element.width <| Element.minimum 120 Element.shrink
                , publicKeyLabelStyle
                ]
                (Element.text "Public Key:")
            , publicKeyValue
            ]
        ]
