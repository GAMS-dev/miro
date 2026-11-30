import json
import os
import unittest

from selenium.webdriver.common.by import By
from selenium.webdriver.support import expected_conditions as EC
from selenium.webdriver.support.ui import WebDriverWait

from ..util import create_driver
from .engine_stub import USERNAME

UI_URL = os.getenv("MIRO_PROXY_URL", "http://docker:8080")


class OidcLoginTests(unittest.TestCase):
    def setUp(self):
        self.driver = create_driver()

    def tearDown(self):
        self.driver.quit()

    def test_login(self):
        self.driver.get(UI_URL)
        wait = WebDriverWait(self.driver, 30)
        wait.until(EC.element_to_be_clickable((By.NAME, "username"))).send_keys("idp_user")
        self.driver.find_element(By.NAME, "claims").send_keys(
            json.dumps({"email": "idp_user@example.com"})
        )
        self.driver.find_element(By.CSS_SELECTOR, "[type='submit']").click()
        user_name = wait.until(EC.visibility_of_element_located((By.CSS_SELECTOR, "#navbar .navbar-user .user-name")))
        self.assertEqual(user_name.text, USERNAME)
