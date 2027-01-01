# Builds a moderation model in a real jamovi (docker image) with a headless
# browser: opens the bundled data, fills three constructs, drags predictors,
# adds the interaction and takes screenshots of the panel and the results.
# ES: Arma un modelo de moderación en un jamovi real (imagen docker) con un
# navegador sin pantalla y guarda capturas del panel y los resultados.
# Usage: python tests/ui/probe.py OUT [chromium executable]
import re, sys, time
from playwright.sync_api import sync_playwright

OUT = sys.argv[1]
EXE = sys.argv[2] if len(sys.argv) > 2 else None
fails = 0

with sync_playwright() as p:
    browser = p.chromium.launch(executable_path=EXE, args=["--no-sandbox", "--no-proxy-server"])
    page = browser.new_page(viewport={"width": 1700, "height": 1500})
    page.set_default_timeout(6000)
    page.on("console", lambda m: print("console:", m.text[:200]) if m.type == "error" else None)
    page.on("pageerror", lambda e: print("pageerror:", e))

    def shot(name):
        page.screenshot(path=f"{OUT}/{name}.png")

    def step(what, fn, wait=.6):
        global fails
        try:
            fn()
            print("ok  ", what)
        except Exception as e:
            fails += 1
            print("FAIL", what, str(e)[:200])
        time.sleep(wait)

    page.goto("http://127.0.0.1:41337/", wait_until="load")
    time.sleep(5)
    step("menu", lambda: page.mouse.click(30, 20))
    step("open", lambda: page.get_by_text("Open", exact=True).first.click())
    step("library", lambda: page.get_by_text("Data Library", exact=True).first.click(), 1)
    step("folder", lambda: page.get_by_text("MODsemLab", exact=True).first.dblclick(), 1)
    step("data set", lambda: page.get_by_text("Job demands", exact=False).first.dblclick(), 4)
    step("tab", lambda: page.get_by_text("Analyses", exact=True).first.click())
    step("ribbon", lambda: page.get_by_text("MODsem Lab", exact=True).first.click())
    def menu_item():
        # the same words are also the label of the module's menu
        # ES: las mismas palabras son también la etiqueta del menú
        hits = page.get_by_text("Latent Moderation", exact=True)
        for i in reversed(range(hits.count())):
            if hits.nth(i).is_visible():
                try:
                    return hits.nth(i).click(timeout=1500)
                except Exception:
                    pass
        raise Exception("menu item not found")
    step("analysis", menu_item, 5)
    shot("1-opened")
    opts = next(f for f in page.frames if ":41338/" in f.url)

    def visible(text, exact=True):
        loc = opts.get_by_text(text, exact=exact)
        hits = [loc.nth(i) for i in range(loc.count()) if loc.nth(i).is_visible()]
        if not hits:
            raise Exception("not visible: " + text)
        return hits

    def arrow(near):
        # the transfer button next to the target that has the focus
        # ES: el botón de transferencia junto al destino enfocado
        btn = opts.locator("button.jmv-variable-transfer")
        boxes = [(abs(btn.nth(i).bounding_box()["y"] - near), i) for i in range(btn.count()) if btn.nth(i).is_visible()]
        btn.nth(min(boxes)[1]).click()

    for k, prefix in enumerate(["dem", "sup", "exh"]):
        if k:
            step("add construct", lambda: visible("Add New Construct")[0].click())
            step("focus", lambda: visible("drag indicators here")[-1].click())
        for j in (1, 2, 3):
            step(f"{prefix}{j}", lambda: (visible(f"{prefix}{j}")[0].click(), arrow(0)), .5)
    for k, name in enumerate(["Demands", "Support", "Exhaustion"]):
        box = opts.locator("input[type=text]").nth(k)
        step("name " + name, lambda: (box.fill(name), box.press("Enter")), 1)
    shot("2-constructs")
    step("focus the row", lambda: visible("Exhaustion \u2190", False)[0].click())
    y = opts.get_by_text("Predictors of Each Construct").first.bounding_box()["y"]
    step("select two", lambda: (visible("Demands")[0].click(), visible("Support")[0].click(modifiers=["Control"])))
    step("transfer", lambda: arrow(y), 8)
    shot("3-structural")
    step("compare", lambda: visible("Compare the four methods")[0].click(), 12)
    page.set_viewport_size({"width": 1700, "height": 4600})
    time.sleep(3)
    shot("4-results")
    browser.close()
sys.exit(fails > 0)
