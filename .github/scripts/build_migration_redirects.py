"""Build compatibility redirects and historical fragment aliases."""

import argparse
import html
from html.parser import HTMLParser
import json
from pathlib import Path
from posixpath import normpath


class FragmentIDs(HTMLParser):
    def __init__(self, source):
        super().__init__()
        self.ids = set()
        self.headings = []
        self.feed(source)

    def handle_starttag(self, tag, attrs):
        self.ids.update(value for key, value in attrs if key == "id")
        anchor = dict(attrs).get("id")
        if tag in ("h1", "h2", "h3", "h4", "h5", "h6") and anchor:
            self.headings.append((tag, anchor))


WEBHOOK_FRAGMENTS = {
    "en": {
        "configure-oauth2-client-credentials": "authenticate-the-http-request",
        "create-http-service": "before-you-begin",
        "create-webhook": "create-a-webhook",
        "events": "select-which-events-to-forward",
        "features": "",
        "get-started": "before-you-begin",
        "how-it-works": "select-which-events-to-forward",
        "messages": "select-which-events-to-forward",
        "test-webhook": "trigger-and-verify-an-event",
        "webhook": "",
    },
    "zh": {
        "webhook": "",
        "事件": "选择要转发的事件",
        "创建-http-服务": "前提条件",
        "创建-webhook": "创建-webhook",
        "工作原理": "选择要转发的事件",
        "开始使用": "前提条件",
        "特性与优势": "",
        "测试-webhook": "触发并验证事件",
        "消息": "选择要转发的事件",
        "配置-oauth2-客户端凭证认证": "对-http-请求进行认证",
    },
}


def build_redirects(dist, product, version):
    manifest = Path(__file__).with_name("integration_redirects.json")
    integration_routes = json.loads(manifest.read_text(encoding="utf-8"))
    for locale, locale_routes in integration_routes.items():
        routes = dict(locale_routes)
        if locale in WEBHOOK_FRAGMENTS:
            routes["data-integration/webhook.html"] = {
                "target": "data-integration/webhook.html",
                "fragments": WEBHOOK_FRAGMENTS[locale],
            }
        for old_path, route in routes.items():
            prefix = f"{locale}/{product}/{version}/develop"
            write_redirect(dist, prefix, old_path, route, locale)


# A panel ID is not the hash used by the Vue tab control. Activate the
# matching control after hydration without adding another history entry.
TAB_SCRIPT = """
  const page = location.pathname;
  function showPanel() {
    if (location.pathname !== page) return;
    let id;
    try { id = decodeURIComponent(location.hash.slice(1)); } catch { return; }
    if (Object.hasOwn(aliases, id)) {
      const target = new URL(aliases[id], location.origin);
      if (target.pathname !== page) return;
      id = decodeURIComponent(target.hash.slice(1));
      if (!id.endsWith("-pane")) return;
      target.search = location.search;
      history.replaceState(history.state, "", target);
    }
    const panel = document.getElementById(id);
    if (panel?.getAttribute("role") !== "tabpanel") return;
    const tab = document.querySelector(`[role="tab"][aria-controls="${CSS.escape(id)}"]`);
    if (!tab) return;
    if (tab.getAttribute("aria-selected") !== "true") {
      tab.addEventListener("click", event => event.preventDefault(), {once: true});
      tab.click();
    }
    requestAnimationFrame(() => tab.scrollIntoView({block: "center"}));
  }
  window.addEventListener("load", showPanel, {once: true});
  window.addEventListener("hashchange", showPanel);
"""


def write_redirect(dist, prefix, old_path, route, locale):
    target = normpath(f"/{prefix}/{route['target']}")
    fragments = dict(route["fragments"])
    source = dist / prefix / old_path
    fragment_pages = route.get("fragment_pages", {})
    pages = {}
    for page in {route["target"], *fragment_pages.values()}:
        destination = dist / prefix / page
        pages[page] = FragmentIDs(destination.read_text(encoding="utf-8"))
    for anchor, value in fragments.items():
        page = fragment_pages.get(anchor, route["target"])
        if not value or value in pages[page].ids:
            continue
        # Japanese migration pages initially use English text. When their headings
        # are translated, resolve an English destination ID using the corresponding
        # heading in the same-version Japanese page, if its structure is unchanged.
        if locale == "ja":
            english_prefix = "en/" + prefix.split("/", 1)[1]
            english = FragmentIDs((dist / english_prefix / page).read_text(encoding="utf-8"))
            translated = pages[page].headings
            if [tag for tag, _ in english.headings] == [tag for tag, _ in translated]:
                translated_ids = {old: new for (_, old), (_, new) in zip(english.headings, translated)}
                if value in translated_ids:
                    fragments[anchor] = translated_ids[value]
                    continue
        raise ValueError(f"Missing redirect fragments in {page}: {value}")
    paths = {anchor: normpath(f"/{prefix}/{page}") for anchor, page in fragment_pages.items()}

    # A restored page serves its real document. Only historical fragments that
    # are absent from that document need browser-side compatibility handling.
    if source.exists():
        if normpath(old_path) != normpath(route["target"]):
            raise ValueError(f"Redirect would overwrite a built page: {source}")
        document = source.read_text(encoding="utf-8")
        existing = FragmentIDs(document).ids
        aliases = {
            anchor: normpath(f"/{prefix}/{fragment_pages.get(anchor, route['target'])}")
            + (f"#{value}" if value else "")
            for anchor, value in fragments.items() if anchor and anchor not in existing
        }
        if aliases or route.get("activate_tabs"):
            script = f"""<script>
(() => {{
  const aliases = {json.dumps(aliases, ensure_ascii=False)};{TAB_SCRIPT if route.get("activate_tabs") else ""}
  let fragment = location.hash.slice(1);
  try {{ fragment = decodeURIComponent(fragment); }} catch {{}}
  if (!Object.hasOwn(aliases, fragment)) return;
  const destination = new URL(aliases[fragment], location.origin);
  destination.search = location.search;
  location.replace(destination.href);
}})();
</script>
"""
            if "</head>" not in document:
                raise ValueError(f"Missing head in built page: {source}")
            source.write_text(document.replace("</head>", script + "</head>", 1), encoding="utf-8")
        return

    escaped_target = html.escape(target, quote=True)
    label = "前往新版文档" if locale == "zh" else "Go to the updated documentation"
    content = f"""<!doctype html>
<html lang="{locale}">
<meta charset="utf-8">
<title>{label}</title>
<link rel="canonical" href="{escaped_target}">
<script>
const fragments = {json.dumps(fragments, ensure_ascii=False)};
const fragmentPages = {json.dumps(paths, ensure_ascii=False)};
let fragment = location.hash.slice(1);
try {{ fragment = decodeURIComponent(fragment); }} catch {{}}
const path = Object.hasOwn(fragmentPages, fragment) ? fragmentPages[fragment] : {json.dumps(target)};
const destination = new URL(path, location.origin);
if (Object.hasOwn(fragments, fragment)) destination.hash = fragments[fragment];
destination.search = location.search;
location.replace(destination.href);
</script>
<noscript><meta http-equiv="refresh" content="0; url={escaped_target}"></noscript>
<p><a href="{escaped_target}">{label}</a></p>
</html>
"""
    source.parent.mkdir(parents=True, exist_ok=True)
    source.write_text(content, encoding="utf-8")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("dist", type=Path)
    parser.add_argument("product")
    parser.add_argument("version")
    args = parser.parse_args()
    build_redirects(args.dist, args.product, args.version)
