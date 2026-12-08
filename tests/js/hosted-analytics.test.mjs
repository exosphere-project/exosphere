import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { describe, test } from "node:test";
import vm from "node:vm";

const hosts = ["try", "try-dev", "jetstream2"];

const readConfig = (host) =>
  readFileSync(
    new URL(
      `../../environment-configs/${host}.exosphere.app-config.js`,
      import.meta.url
    ),
    "utf8"
  );

const page = "http://app.exosphere.localhost:8000/projects/ghi/servers/jkl";
const pageWithQuery = `${page}?show=all#top`;

const referrers = [
  { referrer: "", reported: "" },
  {
    referrer:
      "http://app.exosphere.localhost:8000/projects/abc/servers/def?x=1",
    reported: "http://app.exosphere.localhost:8000",
  },
  {
    referrer: "https://www.example.org/search?q=exosphere#results",
    reported: "https://www.example.org",
  },
  // URL.origin is "null" for a scheme that isn't special.
  {
    referrer: "android-app://com.example/",
    reported: "android-app://com.example",
  },
];

const pageViews = [
  { url: "/projects/:project/servers/:server", title: "Server" },
  { url: "/projects/:project", title: "Project" },
];

const load = (source, { href = page, referrer = "" }) => {
  const window = new EventTarget();
  const context = vm.createContext({
    window,
    location: new URL(href),
    document: {
      referrer,
      createElement: () => ({}),
      getElementsByTagName: () => [{ parentNode: { insertBefore: () => {} } }],
    },
    URL,
  });
  vm.runInContext(source, context);
  return {
    // Copied out of the sandbox, whose arrays fail deepStrictEqual against ours.
    queue: () => structuredClone(window._paq),
    view: (detail) =>
      window.dispatchEvent(new CustomEvent("exosphere:pageview", { detail })),
  };
};

/** The URL, referrer & title Matomo reports with each trackPageView, as the queue leaves them. */
const trackedViews = (queue) =>
  queue.reduce(
    ({ settings, views }, [command, value]) =>
      command === "trackPageView"
        ? { settings, views: [...views, settings] }
        : { settings: { ...settings, [command]: value }, views },
    { settings: {}, views: [] }
  ).views;

const customUrls = (queue) =>
  queue.filter(([command]) => command === "setCustomUrl").map(([, url]) => url);

const pick = ({ setCustomUrl, setReferrerUrl, setDocumentTitle }) => ({
  setCustomUrl,
  setReferrerUrl,
  setDocumentTitle,
});

for (const host of hosts) {
  describe(`${host} Matomo tracking`, () => {
    test("reports the page's address without its query or fragment", () => {
      for (const href of [pageWithQuery, `${page}#token=fake`]) {
        assert.deepEqual(customUrls(load(readConfig(host), { href }).queue()), [
          page,
        ]);
      }
    });

    for (const { referrer, reported } of referrers) {
      test(`reports routes, & only the scheme & host of referrer "${referrer}"`, () => {
        const tracker = load(readConfig(host), {
          href: pageWithQuery,
          referrer,
        });
        assert.deepEqual(
          trackedViews(tracker.queue()),
          [],
          "tracked before Elm"
        );

        pageViews.forEach(tracker.view);
        const queue = tracker.queue();
        assert.deepEqual(trackedViews(queue).map(pick), [
          {
            setCustomUrl: pageViews[0].url,
            setReferrerUrl: reported,
            setDocumentTitle: pageViews[0].title,
          },
          {
            setCustomUrl: pageViews[1].url,
            setReferrerUrl: pageViews[0].url,
            setDocumentTitle: pageViews[1].title,
          },
        ]);
        assert.deepEqual(customUrls(queue), [
          page,
          ...pageViews.map(({ url }) => url),
        ]);
        assert.ok(!queue.some(([command]) => command === "enableLinkTracking"));
      });
    }
  });
}

test("hosted Matomo snippets differ only in site ID", () => {
  const snippets = hosts.map((host) => {
    const source = readConfig(host);
    const start = source.indexOf("/* Matomo tracking code */");
    assert.notEqual(start, -1, `${host} has no Matomo snippet`);
    const snippet = source.slice(start);
    const siteId = /\["setSiteId", "(\d+)"\]/.exec(snippet);
    assert.ok(siteId, `${host} sets no site ID`);
    return { siteId: siteId[1], body: snippet.replace(siteId[0], "") };
  });
  for (const { body } of snippets.slice(1)) {
    assert.equal(body, snippets[0].body);
  }
  assert.equal(
    new Set(snippets.map(({ siteId }) => siteId)).size,
    hosts.length
  );
});
