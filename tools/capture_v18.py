# Screenshots of ExerciseSignal 1.0.0 for manuscript v18 (app running on port 8765): Data, Tests, Tasks, Sessions and Compare
# sessions, each with the systems switch on (Figures S1-S6 of the supplement)
import asyncio, sys
from playwright.async_api import async_playwright
OUT = sys.argv[1] if len(sys.argv) > 1 else "figures"
async def main():
    async with async_playwright() as p:
        b = await p.chromium.launch(); pg = await b.new_page(viewport={"width": 1400, "height": 1000})
        await pg.goto("http://127.0.0.1:8765"); await pg.wait_for_timeout(5000)
        await pg.add_style_tag(content=".es-footer{display:none !important}")  # funding footer hidden for blinded review figures
        await pg.screenshot(path=f"{OUT}/FigureS0_v12_learn.png", full_page=True)
        await pg.click("a.nav-link:has-text('Data')"); await pg.wait_for_timeout(5000)
        await pg.screenshot(path=f"{OUT}/FigureS1_v12_data.png", full_page=True)
        await pg.click("a.nav-link:has-text('Tests')"); await pg.wait_for_timeout(4000)
        await pg.locator("#systems_t").check(force=True); await pg.wait_for_timeout(9000)
        await pg.screenshot(path=f"{OUT}/FigureS2_v12_tests.png", full_page=True)
        await pg.click("a.nav-link:has-text('Tasks')"); await pg.wait_for_timeout(5000)
        await pg.locator("#systems_k").check(force=True); await pg.wait_for_timeout(4000)
        await pg.screenshot(path=f"{OUT}/FigureS5_v18_task.png", full_page=True)
        await pg.select_option("#tfam", "Running"); await pg.wait_for_timeout(2500); await pg.select_option("#tvar", "Treadmill"); await pg.wait_for_timeout(2500)
        await pg.click("a.nav-link:has-text('Compare variations')"); await pg.wait_for_timeout(7000)
        await pg.screenshot(path=f"{OUT}/FigureS6_v18_task_compare.png", full_page=True)
        await pg.click("a.nav-link:has-text('Sessions')"); await pg.wait_for_timeout(4000)
        await pg.locator("#systems_s").check(force=True); await pg.wait_for_timeout(9000)
        await pg.screenshot(path=f"{OUT}/FigureS3_v12_sessions.png", full_page=True)
        await pg.click("a.nav-link:has-text('Compare sessions')"); await pg.wait_for_timeout(9000)
        await pg.screenshot(path=f"{OUT}/FigureS4_v12_compare.png", full_page=True)
        await b.close()
asyncio.run(main())
