declare namespace Exosphere {
  type RGB = {
    r: number;
    g: number;
    b: number;
  };

  type Palette = {
    primary: RGB;
    secondary: RGB;
  };

  type Theme = {
    light: Palette;
    dark: Palette;
  };

  type SentryConfig = {
    dsnPublicKey: string;
    dsnHost: string;
    dsnProjectId: string;
    releaseVersion: string;
    environmentName: string;
  };

  type OpenIdConnectLoginConfig = {
    keystoneAuthUrl: string;
    webssoUrl: string;
    oidcLoginIcon: string;
    oidcLoginButtonLabel: string;
    oidcLoginButtonDescription: string;
  };

  type Localization = {
    openstackWithOwnKeystone: "cloud" | string;
    openstackSharingKeystoneWithAnother: "region" | string;
    unitOfTenancy: "project" | string;
    maxResourcesPerProject: "resource limit" | string;
    pkiPublicKeyForSsh: "SSH public key" | string;
    virtualComputer: "instance" | string;
    virtualComputerHardwareConfig: "size" | string;
    cloudInitData: "boot script" | string;
    commandDrivenTextInterface: "terminal" | string;
    staticRepresentationOfBlockDeviceContents: "image" | string;
    blockDevice: "volume" | string;
    share: "share" | string;
    objectStoreContainer: "container" | string;
    objectStoreObject: "object" | string;
    accessRule: "access rule" | string;
    exportLocation: "export location" | string;
    nonFloatingIpAddress: "internal IP address" | string;
    floatingIpAddress: "floating IP address" | string;
    publiclyRoutableIpAddress: "public IP address" | string;
    securityGroup: "firewall ruleset" | string;
    graphicalDesktopEnvironment: "graphical desktop" | string;
    hostname: "hostname" | string;
    credential: "credential" | string;
  };

  type CloudUserApplicationProxy = {
    region: null | string;
    hostname: string;
  };

  type CloudDnsZone = {
    region: null | string;
    zone: string;
  };

  type CloudMetadataFilter = {
    filterKey: string;
    filterValue: string;
  };

  type CloudInstanceType = {
    friendlyName: string;
    description: string;
    logo: string;
    versions: Array<{
      friendlyName: string;
      isPrimary: boolean;
      imageFilters: {
        name?: string;
        uuid?: string;
        visibility?: "private" | "shared" | "community" | "public";
        osDistro?: string;
        osVersion?: string;
        metadata?: CloudMetadataFilter;
      };
      restrictFlavorIds: null | Array<string>;
    }>;
  };

  type ServerActions =
    | "Confirm"
    | "Revert"
    | "Lock"
    | "Unlock"
    | "Start"
    | "Unpause"
    | "Resume"
    | "Unshelve"
    | "Suspend"
    | "Shelve"
    | "Resize"
    | "Reboot"
    | "Delete"
    | "Pause"
    | "Stop";

  type CloudFlavorGroup = {
    matchOn: string;
    title: string;
    description: null | string;
    disallowedActions: Array<ServerActions | string>;
  };

  type CloudCustomResource = {
    resource: string;
    friendlyName: string;
    alias?: null | string;
  };

  type CloudSecurityGroup = {
    name: string;
    description: null | string;
    rules: Array<{
      ethertype: string;
      direction: string;
      protocol?: null | string;
      port_range_min?: null | number;
      port_range_max?: null | number;
      remote_ip_prefix?: null | string;
      remote_group_id?: null | string;
      description?: null | string;
    }>;
  };

  type CloudStatusPage = {
    provider: "status.io";
    pageId: string;
    url: string;
  };

  type CloudConfig = {
    keystoneHostname: string;
    friendlyName: string;
    userAppProxy: null | Array<CloudUserApplicationProxy>;
    dnsZones?: null | Array<CloudDnsZone>;
    imageExcludeFilter: null | CloudMetadataFilter;
    featuredImageNamePrefix: null | string;
    instanceTypes: Array<CloudInstanceType>;
    flavorGroups: Array<CloudFlavorGroup>;
    customResources?: Array<CloudCustomResource>;
    securityGroups?: null | { [region in string]: CloudSecurityGroup };
    desktopMessage: null | string;
    statusPage?: null | CloudStatusPage;
  };

  type CloudConfigs = {
    clouds: Array<CloudConfig>;
  };

  type Banner = {
    message: string;
    level?: "default" | "info" | "success" | "warning" | "danger";
    startsAt?: string;
    endsAt?: string;
  };

  type Configuration = {
    showDebugMsgs: boolean;
    cloudCorsProxyUrl: null | string;
    urlPathPrefix: null | string;
    palette: null | Theme;
    topBarShowAppTitle: boolean;

    appTitle: null | string;
    logo: null | string;

    favicon: null | string;
    defaultLoginView: null | string;
    aboutAppMarkdown: null | string;
    supportInfoMarkdown: null | string;
    userSupportEmailAddress: null | string;
    userSupportEmailSubject: null | string;
    instanceConfigMgtRepoUrl: null | string;
    instanceConfigMgtRepoCheckout: null | string;
    sentryConfig: null | SentryConfig;
    openIdConnectLoginConfig: null | OpenIdConnectLoginConfig;
    localization: null | Localization;
    bannersUrl: null | string;
    version?: null | string;
  };

  type AnalyticsPageView = {
    url: string;
    title: string;
  };
}

interface WindowEventMap {
  "exosphere:pageview": CustomEvent<Exosphere.AnalyticsPageView>;
}
