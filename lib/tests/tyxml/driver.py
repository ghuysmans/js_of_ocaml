#!/usr/bin/env python3
from selenium import webdriver
from selenium.webdriver.chrome.options import Options
from selenium.webdriver.support.ui import WebDriverWait
import sys

opt = Options()
opt.add_argument("--headless")
driver = webdriver.Chrome(options=opt)
driver.get("file://" + sys.argv[1])

WebDriverWait(driver, 10).until(
    lambda driver:
        driver.execute_script("return window.webtest != undefined"))

driver.execute_script("webtest.run()")

WebDriverWait(driver, 13).until(
    lambda driver:
        driver.execute_script("return webtest.finished"))

passed = driver.execute_script("return webtest.passed")

driver.quit()

if not passed:
    sys.exit(1)
