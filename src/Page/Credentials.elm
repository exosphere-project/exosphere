module Page.Credentials exposing (Model, Msg, init, update, view)

import Element
import Element.Input as Input
import FeatherIcons as Icons
import File.Download
import Helpers.Credentials as Credentials
import Helpers.String
import Style.Widgets.Code exposing (codeSpan, copyableCodeSpan)
import Style.Widgets.Icon exposing (featherIcon)
import Style.Widgets.Link as Link
import Style.Widgets.Spacer exposing (spacer)
import Style.Widgets.Text as Text
import Types.Project exposing (Project)
import Types.SharedMsg as SharedMsg
import View.Types


type alias Model =
    ()


type CredentialFile
    = CloudsYaml
    | OpenRcSh
    | OpenRcPs1


type Msg
    = GotDownload CredentialFile


init : Project -> Model
init _ =
    ()


update : Msg -> Project -> Model -> ( Model, Cmd Msg, SharedMsg.SharedMsg )
update msg project model =
    case msg of
        GotDownload credentialFile ->
            -- Building the file on click keeps its application credential secret out of the page,
            -- where a link's data: URL would hold it for analytics, extensions & any other script to
            -- read. File.Download clicks a blob: link that it attaches to the page only in Internet
            -- Explorer.
            ( model
            , File.Download.string (fileName project credentialFile) "text/plain;charset=utf-8" (fileContents project credentialFile)
            , SharedMsg.NoOp
            )


fileName : Project -> CredentialFile -> String
fileName project credentialFile =
    case credentialFile of
        CloudsYaml ->
            "clouds.yaml"

        OpenRcSh ->
            Credentials.projectCloudName project ++ "-openrc.sh"

        OpenRcPs1 ->
            Credentials.projectCloudName project ++ "-openrc.ps1"


fileContents : Project -> CredentialFile -> String
fileContents project credentialFile =
    case credentialFile of
        CloudsYaml ->
            Credentials.getCloudsYaml [ project ]

        OpenRcSh ->
            Credentials.getOpenRcSh project

        OpenRcPs1 ->
            Credentials.getOpenRcPs1 project


view : View.Types.Context -> Project -> Model -> Element.Element Msg
view context project _ =
    let
        openStackClient =
            Link.externalLink context.palette "https://docs.openstack.org/python-openstackclient/latest" "OpenStackClient"

        styledCodeSpan =
            codeSpan context.palette

        downloadButton credentialFile label =
            Input.button (Link.linkStyle context.palette)
                { onPress = Just (GotDownload credentialFile)
                , label = Text.strong label
                }
    in
    Element.column
        [ Element.width Element.fill
        , Element.spacing spacer.px24
        ]
        [ Element.row [ Element.width Element.fill ]
            [ Text.heading context.palette
                []
                (featherIcon [] Icons.terminal)
                (String.join " "
                    [ "Download"
                    , context.localization.credential |> Helpers.String.pluralize |> Helpers.String.toTitleCase
                    , "for"
                    , context.localization.commandDrivenTextInterface
                    , "access"
                    ]
                )
            ]
        , Element.paragraph [ Element.width Element.fill ]
            [ Element.text "Choose "
            , Element.text <| Helpers.String.indefiniteArticle context.localization.credential ++ " "
            , Element.text <| Helpers.String.pluralize context.localization.credential
            , Element.text " format to download and use with "
            , openStackClient
            , Element.text " or other tools."
            ]
        , Element.paragraph [ Element.width Element.fill ]
            [ Element.text "To use use OpenStackClient in your "
            , Element.text context.localization.commandDrivenTextInterface
            , Element.text ", you must "
            , Link.externalLink context.palette "https://docs.jetstream-cloud.org/ui/cli/clients/" "install it on your computer first."
            ]
        , Element.textColumn
            [ Element.spacing spacer.px8, Element.width Element.fill ]
            [ Element.paragraph []
                [ downloadButton CloudsYaml "clouds.yaml"
                , Element.text ", a modern "
                , Element.text <| Helpers.String.pluralize context.localization.credential
                , Element.text " format."
                ]
            , Element.paragraph [ Element.moveRight 24, Element.width Element.fill ]
                [ openStackClient
                , Element.text " will look for a clouds.yaml in the current working directory, followed by "
                , styledCodeSpan "~/.config/openstack"
                , Element.text " or "
                , styledCodeSpan "%LocalAppData%\\OpenStack\\openstack"
                , Element.text " on Windows."
                ]
            , Element.paragraph [ Element.moveRight 24, Element.width Element.fill ]
                [ Element.text "Place your clouds.yaml in one of these locations, and run "
                , copyableCodeSpan context.palette
                    ("openstack --os-cloud=" ++ Credentials.projectCloudName project)
                , Element.text " to get started."
                ]
            , Element.paragraph [ Element.moveRight 24, Element.width Element.fill ]
                [ Element.text "See the "
                , Link.externalLink context.palette "https://docs.openstack.org/python-openstackclient/latest/configuration/index.html#configuration-files" "OpenStack documentation"
                , Element.text " for more information."
                ]
            ]
        , Element.textColumn
            [ Element.spacing spacer.px8, Element.width Element.fill ]
            [ Element.paragraph []
                [ downloadButton OpenRcSh "openrc.sh"
                , Element.text ", classic format for Linux and macOS"
                ]
            , Element.paragraph [ Element.moveRight 24, Element.width Element.fill ]
                [ Element.text ("In your " ++ context.localization.commandDrivenTextInterface ++ ", run ")
                , styledCodeSpan ("source " ++ fileName project OpenRcSh)
                , Element.text ", then any following "
                , styledCodeSpan "openstack"
                , Element.text (" commands in the same " ++ context.localization.commandDrivenTextInterface ++ " window will be authenticated")
                ]
            ]
        , Element.textColumn
            [ Element.spacing spacer.px8, Element.width Element.fill ]
            [ Element.paragraph []
                [ downloadButton OpenRcPs1 "openrc.ps1"
                , Element.text ", classic format for Windows PowerShell"
                ]
            , Element.paragraph [ Element.moveRight 24, Element.width Element.fill ]
                [ Element.text "In a powershell window, run "
                , styledCodeSpan (".\\" ++ fileName project OpenRcPs1)
                , Element.text ", then any following "
                , styledCodeSpan "openstack"
                , Element.text (" commands in the same " ++ context.localization.commandDrivenTextInterface ++ " window will be authenticated")
                ]
            ]
        ]
