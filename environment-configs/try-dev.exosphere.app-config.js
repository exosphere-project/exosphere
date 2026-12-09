"use strict";

/** @type {Exosphere.Configuration} */
var config = {
  showDebugMsgs: false,
  cloudCorsProxyUrl: "https://try-dev.exosphere.app/proxy",
  urlPathPrefix: "exosphere",
  palette: null,
  logo: null,
  favicon: null,
  appTitle: null,
  topBarShowAppTitle: true,
  defaultLoginView: "oidc",
  aboutAppMarkdown:
    "Exosphere is a user-friendly, extensible client for cloud computing. Check out our [README on GitLab](https://gitlab.com/exosphere/exosphere/blob/master/README.md). To ask for help, report a bug, or request a new feature, [create an issue](https://gitlab.com/exosphere/exosphere/issues) on Exosphere's GitLab project. Someone will respond within a day or so. For real-time assistance, try Exosphere chat. Our chat is on [Gitter](https://gitter.im/exosphere-app/community) and [Matrix](https://matrix.to/#/#exosphere:matrix.org). The chat is bridged across both platforms, so join whichever you prefer.\\\n\\\nUse of this site is subject to the Exosphere hosted sites [Privacy Policy](https://gitlab.com/exosphere/exosphere/-/blob/master/docs/privacy-policy.md) and [Acceptable Use Policy](https://gitlab.com/exosphere/exosphere/-/blob/master/docs/acceptable-use-policy.md).",
  supportInfoMarkdown: null,
  userSupportEmailAddress:
    "incoming+exosphere-exosphere-6891229-issue-@incoming.gitlab.com",
  userSupportEmailSubject: null,
  openIdConnectLoginConfig: {
    keystoneAuthUrl: "https://js2.jetstream-cloud.org:5000/identity/v3",
    webssoUrl:
      "https://js2.jetstream-cloud.org/identity/v3/auth/OS-FEDERATION/websso/openid?origin=https://try-dev.exosphere.app/exosphere/oidc-redirector",
    oidcLoginIcon: "assets/img/access-logo.jpg",
    oidcLoginButtonLabel: "Add ACCESS Account",
    oidcLoginButtonDescription: "Jetstream 2 only",
  },
  localization: null,
  instanceConfigMgtRepoUrl: null,
  instanceConfigMgtRepoCheckout: "dev",
  bannersUrl: null,
  sentryConfig: {
    dsnPublicKey: "2c1487a758db4414b30ea690ab46b338",
    dsnHost: "o1143942.ingest.sentry.io",
    dsnProjectId: "6205105",
    releaseVersion: "latest",
    environmentName: "try-dev.exosphere.app",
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
  _paq.push(["setSiteId", "1"]);
  var d = document,
    g = d.createElement("script"),
    s = d.getElementsByTagName("script")[0];
  g.type = "text/javascript";
  g.async = true;
  g.src = u + "matomo.js";
  // @ts-ignore
  s.parentNode.insertBefore(g, s);
})();
