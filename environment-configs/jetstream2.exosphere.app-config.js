"use strict";

/** @type {Exosphere.Configuration} */
var config = {
  showDebugMsgs: false,
  cloudCorsProxyUrl: "https://jetstream2.exosphere.app/proxy",
  urlPathPrefix: "exosphere",
  palette: {
    light: {
      primary: {
        r: 150,
        g: 35,
        b: 38,
      },
      secondary: {
        r: 0,
        g: 0,
        b: 0,
      },
    },
    dark: {
      primary: {
        r: 255,
        g: 70,
        b: 95,
      },
      secondary: {
        r: 0,
        g: 0,
        b: 0,
      },
    },
  },
  logo: "assets/img/jetstream2-logo-white.svg",
  favicon: "assets/img/jetstream2-favicon.ico",
  appTitle: "Exosphere for Jetstream2",
  topBarShowAppTitle: false,
  defaultLoginView: "oidc",
  aboutAppMarkdown:
    "This is the Exosphere interface for [Jetstream2](https://jetstream-cloud.org). If you require assistance, please email help@jetstream-cloud.org and specify you are using jetstream2.exosphere.app.\\\n\\\nUse of this site is subject to the Exosphere hosted sites [Privacy Policy](https://gitlab.com/exosphere/exosphere/-/blob/master/docs/privacy-policy.md) and [Acceptable Use Policy](https://gitlab.com/exosphere/exosphere/-/blob/master/docs/acceptable-use-policy.md).",
  supportInfoMarkdown:
    "See the [documentation](https://docs.jetstream-cloud.org/ui/exo/exo/) to learn about using Exosphere with Jetstream2.\\\n\\\nIn particular, please read about [instance management actions](https://docs.jetstream-cloud.org/general/instancemgt/) or [troubleshooting](https://docs.jetstream-cloud.org/faq/trouble/) for answers to common problems before submitting a request to support staff.\\\n\\\nIf you would like to discuss an issue or idea directly with the Jetstream2 Support team, please consider attending Jetstream2 office hours. These will be held on Tuesdays from 2-3PM ET (dates subject to change for holidays, trainings, or other events). [Join Jetstream2 Office Hours on Zoom](https://iu.zoom.us/j/88646623407)",
  userSupportEmailAddress: "help@jetstream-cloud.org",
  userSupportEmailSubject: "Support Request From Exosphere",
  openIdConnectLoginConfig: {
    keystoneAuthUrl: "https://js2.jetstream-cloud.org:5000/identity/v3",
    webssoUrl:
      "https://js2.jetstream-cloud.org/identity/v3/auth/OS-FEDERATION/websso/openid?origin=https://jetstream2.exosphere.app/exosphere/oidc-redirector",
    oidcLoginIcon: "assets/img/access-logo.jpg",
    oidcLoginButtonLabel: "Add ACCESS Account",
    oidcLoginButtonDescription: "Recommended login method for Jetstream2",
  },
  localization: {
    openstackWithOwnKeystone: "cloud",
    openstackSharingKeystoneWithAnother: "region",
    unitOfTenancy: "allocation",
    maxResourcesPerProject: "quota",
    pkiPublicKeyForSsh: "SSH public key",
    virtualComputer: "instance",
    virtualComputerHardwareConfig: "flavor",
    cloudInitData: "boot script",
    commandDrivenTextInterface: "web shell",
    staticRepresentationOfBlockDeviceContents: "image",
    blockDevice: "volume",
    share: "share",
    objectStoreContainer: "container",
    objectStoreObject: "object",
    accessRule: "share rule",
    exportLocation: "export location",
    nonFloatingIpAddress: "internal IP address",
    floatingIpAddress: "public IP address",
    publiclyRoutableIpAddress: "public IP address",
    securityGroup: "firewall ruleset",
    graphicalDesktopEnvironment: "web desktop",
    hostname: "hostname",
    credential: "credential",
  },
  instanceConfigMgtRepoUrl: null,
  instanceConfigMgtRepoCheckout: null,
  bannersUrl: null,
  sentryConfig: {
    dsnPublicKey: "2c1487a758db4414b30ea690ab46b338",
    dsnHost: "o1143942.ingest.sentry.io",
    dsnProjectId: "6205105",
    releaseVersion: "latest",
    environmentName: "jetstream2.exosphere.app",
  },
  version: null,
};

/* Matomo tracking code */
var _paq = (window._paq = window._paq || []);
/* Exosphere reports each page view as an "exosphere:pageview" event carrying route templates with
   identifiers replaced, & the tracker reports those instead of tracking pages itself. Until the
   first one, strip the query string, which can hold resource IDs, from the page's URL, & report
   only the referrer's scheme & host: when one Exosphere page opens another in a new tab, the
   referrer's path names projects & resources too. Not URL.origin, which is "null" for a scheme
   such as android-app: (https://url.spec.whatwg.org/#concept-url-origin), & would hide the app a
   visit came from. */
_paq.push(["setCustomUrl", location.href.split(/[?#]/)[0]]);
_paq.push([
  "setReferrerUrl",
  document.referrer &&
    (function (referrer) {
      return referrer.protocol + "//" + referrer.host;
    })(new URL(document.referrer)),
]);
(function () {
  /* The first page view keeps the referrer set above, so visits keep their source. Later ones name
     the previous template, as https://developer.matomo.org/guides/spa-tracking does. */
  /** @type {string | null} */
  var previousUrl = null;
  window.addEventListener("exosphere:pageview", function (event) {
    if (previousUrl !== null) {
      _paq.push(["setReferrerUrl", previousUrl]);
    }
    previousUrl = event.detail.url;
    _paq.push(["setCustomUrl", event.detail.url]);
    _paq.push(["setDocumentTitle", event.detail.title]);
    _paq.push(["deleteCustomVariables", "page"]);
    _paq.push(["trackPageView"]);
  });
})();
(function () {
  var u = "//matomo.exosphere.app/";
  _paq.push(["setTrackerUrl", u + "matomo.php"]);
  _paq.push(["setSiteId", "4"]);
  var d = document,
    g = d.createElement("script"),
    s = d.getElementsByTagName("script")[0];
  g.type = "text/javascript";
  g.async = true;
  g.src = u + "matomo.js";
  // @ts-ignore
  s.parentNode.insertBefore(g, s);
})();
