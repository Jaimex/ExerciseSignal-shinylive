# Screenshots of the ExerciseSignal demo for the supplement (app on port 8790): the Tutorial (last tab), one task bout and
# one session, each with the systems view on (Figures S1-S3). The funding footer is hidden for blinded review figures.
# Run: Rscript -e 'ExerciseSignal::run_app()' on port 8790 in a UTF-8 locale, then python3 tools/capture_v20.py figures
import asyncio, sys, io
from playwright.async_api import async_playwright
from PIL import Image
OUT = sys.argv[1] if len(sys.argv) > 1 else "figures"
HIDE = ".es-footer{display:none !important}"
BOX = """sel => { const e = document.querySelector(sel).closest('.card'); const r = e.getBoundingClientRect(); return [r.top + window.scrollY, r.bottom + window.scrollY]; }"""
async def main():
    async with async_playwright() as p:
        b = await p.chromium.launch(); pg = await b.new_page(viewport={"width": 1400, "height": 1000})
        await pg.goto("http://127.0.0.1:8790"); await pg.wait_for_timeout(8000); await pg.add_style_tag(content=HIDE)
        await pg.click("a.nav-link:has-text('Tutorial')"); await pg.wait_for_timeout(2000)
        await pg.screenshot(path=f"{OUT}/FigureS1_v20_tutorial.png")
        await pg.click("#case_run"); await pg.wait_for_timeout(10000)
        await pg.screenshot(path=f"{OUT}/FigureS2_v20_task.png", full_page=True)
        await pg.click("a.nav-link:has-text('Tutorial')"); await pg.wait_for_timeout(1500)
        await pg.click("#case_trimp"); await pg.wait_for_timeout(12000)
        y1 = (await pg.evaluate(BOX, "#ses_rows"))[1]; o0, o1 = await pg.evaluate(BOX, "#org_values")
        full = Image.open(io.BytesIO(await pg.screenshot(full_page=True))).convert("RGB"); w = full.width
        a = full.crop((0, 0, w, int(y1) + 12)); c = full.crop((0, int(o0) - 8, w, int(o1) + 12))
        out = Image.new("RGB", (w, a.height + c.height + 20), (246, 244, 248)); out.paste(a, (0, 0)); out.paste(c, (0, a.height + 20))
        out.save(f"{OUT}/FigureS3_v20_session.png")
        await b.close()
asyncio.run(main())
