# Other Services

Below are examples of how to integrate services like user analytics and in-app user chat/support platforms with Exosphere.

(See [Configuration Options](./config-options.md#example-sentry-configuration) for integrating the Sentry application performance monitoring and error tracking software.)

## Analytics

Exosphere reports each page view as an `exosphere:pageview` event on `window`, whose `detail` holds a `url` & a `title`. Both are route templates such as `/projects/:project/regions/IU/servers/:server`: identifiers are replaced by placeholders & the query string is dropped, so the event never carries project or resource IDs, resource names, folder paths or a login token. The page's own URL & title can carry identifiers & names, & its text names projects & resources. With the `index.html` Exosphere ships, no address or title holds a login token, & no link holds a credential secret: Exosphere takes an OpenID Connect login token out of the address before `config.js` runs, & builds credential files only when they are downloaded. A tracker's script still runs with Exosphere's full access to the page & to its browser storage, which holds login tokens & credential secrets, so load only trackers you trust & keep the features below turned off.

To use an analytics service with Exosphere, add its JavaScript tracking code to the bottom of your `config.js` file, then:

1. Turn off the tracker's own page view tracking, including any tracking of browser history changes, & record a page view for each `exosphere:pageview` event instead, with the event's `url` & `title` in place of the page's own.
2. Turn off automatic link, download & click tracking, & any feature that reads the page itself, such as element autocapture, dead click tracking, heatmaps & session replay. Link tracking reports the whole URL of a clicked link, including in-app links, whose URLs hold project & resource IDs, & the page's text names projects & resources.
3. Strip the query string from any URL the tracker reports before the first event arrives, & report only the scheme & host of the page's referrer: when one Exosphere page opens another in a new tab, the referrer's path holds project & resource IDs.
4. Register the listener in `config.js` itself. It runs before Exosphere starts, so the listener receives the first page view.

Your `config.js` file should look something like this:

```javascript
"use strict";

var config = {
  showDebugMsgs: false,
  /* ... other config options ... */
};

/* Analytics tracking code */
window.addEventListener("exosphere:pageview", function (event) {
  // Replace with your tracker's call that records a page view with a given URL & title.
  yourTracker.trackPageView(event.detail.url, event.detail.title);
});
```

## Chatwoot

The [Chatwoot](https://www.chatwoot.com/) customer engagement platform is an open-source, self-hosted alternative to Intercom and Zendesk. It provides a low-friction way for users to open chat conversations with support staff from within a web application. When enabled a user sees a chat icon on the bottom right of the Exosphere user interface. Pressing on this icon opens the chat interface.

If you wish to use Chatwoot with Exosphere, then:

1. [Install Chatwoot on-premise](https://www.chatwoot.com/docs/self-hosted) (or subscribe to the [cloud-hosted option](https://www.chatwoot.com/pricing))
2. [Add and configure a website channel](https://www.chatwoot.com/docs/product/channels/live-chat/create-website-channel/) for Exosphere in Chatwoot
3. Copy the JavaScript code for the Chatwoot widget from the last step above, or get it from [the website channel configuration page](https://www.chatwoot.com/docs/user-guide/setting-up-chatwootwidget/) (**Important**: only the code contained inside the `<script>` tag) 
4. Add this JavaScript code to the bottom of your `config.js` file

Your `config.js` file should look something like this:

```javascript
"use strict";

var config = {
  showDebugMsgs: false,
  /* ... other config options ... */
};

/* Chatwoot widget code */
(function(d,t) {
  var BASE_URL="https://{$CHATWOOT_URL}";
  var g=d.createElement(t),s=d.getElementsByTagName(t)[0];
  g.src=BASE_URL+"/packs/js/sdk.js";
  g.defer = true;
  g.async = true;
  s.parentNode.insertBefore(g,s);
  g.onload=function(){
    window.chatwootSDK.run({
      websiteToken: '{$CHATWOOT_WEBSITE_TOKEN}}',
      baseUrl: BASE_URL
    })
  }
})(document,"script");
```

In your widget code, `{$CHATWOOT_URL}` would be replaced by your Chatwoot URL and `{$CHATWOOT_WEBSITE_TOKEN}` would be replaced by the token of the website with which you want to integrate Chatwoot.
