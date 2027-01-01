# Opens every box of the panel in a real jamovi and reports the texts that end
# beyond the edge of the panel. jamovi keeps the language of the first browser
# that connects, so restart it before changing LANG.
# ES: Abre todas las cajas del panel en un jamovi real e informa qué textos se
# salen del borde. jamovi conserva el idioma del primer navegador que se conecta.
# Usage: python tests/ui/probe_labels.py OUT LANG [chromium executable]
import sys, time
from playwright.sync_api import sync_playwright

OUT, LANG = sys.argv[1], sys.argv[2]
EXE = sys.argv[3] if len(sys.argv) > 3 else None
NAME = {"en": "Latent Moderation", "es": "Moderación latente"}[LANG]

with sync_playwright() as p:
    browser = p.chromium.launch(executable_path=EXE, args=["--no-sandbox", "--no-proxy-server"])
    page = browser.new_page(viewport={"width": 1500, "height": 1900}, locale=LANG)
    page.goto("http://127.0.0.1:41337/", wait_until="load")
    time.sleep(6)
    page.get_by_text("MODsem Lab", exact=True).first.click()
    time.sleep(1)
    hits = page.get_by_text(NAME, exact=True)
    for i in reversed(range(hits.count())):
        try:
            hits.nth(i).click(timeout=1500)
            break
        except Exception:
            pass
    time.sleep(5)
    opts = next(f for f in page.frames if ":41338/" in f.url)
    # opening a box changes the list of closed ones: take the first each time
    # ES: abrir una caja cambia la lista de cerradas: se toma la primera cada vez
    closed = opts.locator("button.silky-options-collapse-button[aria-expanded=false]")
    total = closed.count()
    for _ in range(total):
        if not closed.count():
            break
        closed.first.click(timeout=3000)
        time.sleep(.5)
    left = closed.count()
    time.sleep(1)
    cut = opts.evaluate("""() => {
        const edge = document.documentElement.clientWidth;
        const out = [];
        const walk = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT);
        while (walk.nextNode()) {
            const node = walk.currentNode, el = node.parentElement;
            if (!node.textContent.trim() || !el.offsetParent || el.closest('select, option, script, style')) continue;
            const range = document.createRange(); range.selectNodeContents(node);
            const box = range.getBoundingClientRect();
            let limit = edge;
            for (let a = el; a && a !== document.body; a = a.parentElement)
                if (getComputedStyle(a).overflowX !== 'visible') limit = Math.min(limit, a.getBoundingClientRect().right);
            if (box.width && box.right > limit + 1) out.push(node.textContent.trim());
        }
        return out;
    }""")
    page.screenshot(path=f"{OUT}/labels-{LANG}.png")
    browser.close()
print("boxes opened:", total - left, "of", total, "- cut off:", cut)
sys.exit(bool(cut) or total == 0 or left > 0)
