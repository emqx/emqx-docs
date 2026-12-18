"""Build static compatibility routes for retired documentation pages."""

import argparse
import html
from html.parser import HTMLParser
import json
from pathlib import Path
from posixpath import normpath
from shutil import copy2


class FragmentIDs(HTMLParser):
    def __init__(self, source):
        super().__init__()
        self.ids = set()
        self.feed(source)

    def handle_starttag(self, tag, attrs):
        self.ids.update(value for key, value in attrs if key == "id")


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
    for locale, fragments in WEBHOOK_FRAGMENTS.items():
        routes = {
            "data-integration/webhook.html": {
                "target": "integrations/http/webhook.html",
                "fragments": fragments,
            },
            **integration_routes[locale],
        }
        for old_path, route in routes.items():
            prefix = f"{locale}/{product}/{version}/develop"
            write_redirect(dist, prefix, old_path, route, locale)

        # The latest edge rule also matches static resources under the old directory.
        directory = dist / prefix / "data-integration"
        for source in directory.rglob("*"):
            if source.is_file():
                destination = dist / prefix / "_legacy/data-integration" / source.relative_to(directory)
                if not destination.exists():
                    destination.parent.mkdir(parents=True, exist_ok=True)
                    copy2(source, destination)


def write_redirect(dist, prefix, old_path, route, locale):
    target = normpath(f"/{prefix}/{route['target']}")
    fragments = route["fragments"]
    source = dist / prefix / old_path
    # The edge 301 cannot see the URL fragment. Serve the same compatibility
    # page at a separate path so the browser can still resolve legacy anchors.
    compatibility = dist / prefix / "_legacy" / old_path
    for path in (source, compatibility):
        if path.exists():
            raise ValueError(f"Redirect would overwrite a built page: {path}")
    fragment_pages = route.get("fragment_pages", {})
    ids_by_page = {}
    for page in {route["target"], *fragment_pages.values()}:
        destination = dist / prefix / page
        ids_by_page[page] = FragmentIDs(destination.read_text(encoding="utf-8")).ids
    for anchor, value in fragments.items():
        page = fragment_pages.get(anchor, route["target"])
        if value and value not in ids_by_page[page]:
            raise ValueError(f"Missing redirect fragments in {page}: {value}")
    paths = {anchor: normpath(f"/{prefix}/{page}") for anchor, page in fragment_pages.items()}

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
    for path in (source, compatibility):
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("dist", type=Path)
    parser.add_argument("product")
    parser.add_argument("version")
    args = parser.parse_args()
    build_redirects(args.dist, args.product, args.version)
