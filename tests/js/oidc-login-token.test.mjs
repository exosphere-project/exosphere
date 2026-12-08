import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { test } from "node:test";
import vm from "node:vm";

const loginScript = [
  ...readFileSync(
    new URL("../../index.html", import.meta.url),
    "utf8"
  ).matchAll(/<script>([\s\S]*?)<\/script>/g),
]
  .map(([, body]) => body)
  .find((body) => body.includes("exosphereTakeOidcLoginToken"));

const load = (href) => {
  assert.ok(loginScript, "index.html has no login-token script");
  const location = new URL(href);
  const replacements = [];
  const window = vm.createContext({
    location,
    history: {
      state: null,
      replaceState: (_state, _title, url) => {
        replacements.push(url);
        location.href = new URL(url, location).href;
      },
    },
    URLSearchParams,
  });
  window.window = window;
  vm.runInContext(loginScript, window);
  return {
    address: location.href,
    replacements,
    take: () => window.exosphereTakeOidcLoginToken(),
  };
};

const login = "https://try.exosphere.app/exosphere/auth/oidc-login";

for (const [href, token] of [
  [`${login}#token=fake-c%2Bd`, "fake-c+d"],
  [`${login}?token=fake-a%2Bb`, "fake-a+b"],
  [`${login}/#token=fake-e`, "fake-e"],
]) {
  test(`takes the login token out of ${href}, once`, () => {
    const page = load(href);
    assert.equal(page.address, href.split(/[?#]/)[0]);
    assert.deepEqual([page.take(), page.take()], [token, null]);
  });
}

for (const href of [
  "https://try.exosphere.app/exosphere/home?token=kept",
  `${login}/help?token=kept`,
]) {
  test(`leaves ${href} alone`, () => {
    const page = load(href);
    assert.deepEqual(page.replacements, []);
    assert.equal(page.take(), null);
  });
}
