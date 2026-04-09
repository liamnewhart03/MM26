from selenium import webdriver
from selenium.webdriver.chrome.service import Service
from selenium.webdriver.common.by import By
from selenium.webdriver.support.ui import Select
import pandas as pd
import time
from webdriver_manager.chrome import ChromeDriverManager
from datetime import datetime, timedelta
from selenium.webdriver.support.ui import WebDriverWait
from selenium.webdriver.support import expected_conditions as EC
from io import StringIO
from selenium.webdriver.common.keys import Keys

dates = pd.read_csv('startDates.csv')
dates['FirstGameDate'] = pd.to_datetime(dates['FirstGameDate'])
dates['preTourney'] = dates['FirstGameDate'] - timedelta(days=1)
dates['twoWeeks'] = dates['preTourney'] - timedelta(weeks=2)
dates['threeWeeks'] = dates['preTourney'] - timedelta(weeks=3)
dates['fourWeeks'] = dates['preTourney'] - timedelta(weeks=4)

driver = webdriver.Chrome(service=Service(ChromeDriverManager().install()))

bart = 'https://barttorvik.com/#'

driver.get(bart)

#get links for each year's data
year = driver.find_element(By.ID, 'yeardrop')
year_options = year.find_elements(By.TAG_NAME, 'option')
year_links = [f"https://barttorvik.com/{x.get_attribute('value')}" for x in year_options if '2020' not in x.get_attribute('value')][2:]

dates_range = ['twoWeeks', 'threeWeeks', 'fourWeeks']

#looping to get all years of data
for link in year_links:
    year = link.split('=')[1]
    if int(year) in [2008,2011,2012,2014,2015,2016,2018,2020,2022,2023,2024,2026]:
        continue
    driver.get(link)
    for span in dates_range:
        beg_val = dates.loc[dates['Year'] == int(year), span].iloc[0]
        end_val = dates.loc[dates['Year'] == int(year), 'FirstGameDate'].iloc[0]
        wait = WebDriverWait(driver, 10)
        begin = wait.until(EC.element_to_be_clickable((By.NAME, 'begin')))
        begin.send_keys(Keys.CONTROL, 'a')
        begin.send_keys(Keys.BACKSPACE)
        begin.send_keys(beg_val.strftime('%Y%m%d'))
        begin.send_keys(Keys.RETURN)
        begin.send_keys(Keys.RETURN)
        time.sleep(1)
        end = wait.until(EC.element_to_be_clickable((By.NAME, 'end')))
        end.send_keys(Keys.CONTROL, 'a')
        end.send_keys(Keys.BACKSPACE)
        end.send_keys(end_val.strftime('%Y%m%d'))
        end.send_keys(Keys.RETURN)
        end.send_keys(Keys.RETURN)
        time.sleep(3)
        attempt = 0
        max_attempts = 5
        while attempt < max_attempts:
            body = driver.find_element(By.ID, 'content')
            table = body.find_elements(By.TAG_NAME, 'table')
            html = table[0].get_attribute('outerHTML')
            df = pd.read_html(StringIO(html))[0]
            if len(df) > 50:
                break
            print('mission failed')
            attempt += 1
            time.sleep(2)

        df.columns = df.columns.get_level_values(1)
        temp = df['Team'].str.contains('seed', na=False)
        df.loc[temp, 'Team'] = (
            df.loc[temp, 'Team'].str.split(',').str[0].str.split(' ').str[:-2].str.join(' ').str.strip()
        )
        for column in df.columns[6:]:
            df[column] = df[column].str.split(' ').str[0]
        df.to_csv(f'{year}bart{span}.csv', index=False)
        time.sleep(2)

driver.quit()

