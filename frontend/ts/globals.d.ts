// Ambient globals for the two vendored libraries loaded as plain
// <script defer> tags (Api.Html.pageShell) — htmx.min.js and
// alpine-csp.min.js ship no official TypeScript types of their own,
// and npm-installing @types packages for either would pull in a Node
// dependency this bundle's "zero Node dependency at runtime or test
// time" invariant (MOD-4b §3.1) never actually needs at build time
// either. Only the handful of members frontend/ts/ actually calls are
// declared — never a full re-typing of either library.
interface HtmxGlobal {
  ajax(method: string, url: string, target: string | Element): void;
}

interface AlpineGlobal {
  data(name: string, factory: () => object): void;
}

declare const htmx: HtmxGlobal;
declare const Alpine: AlpineGlobal;
