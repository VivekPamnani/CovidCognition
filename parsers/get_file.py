from pprint import pprint
import requests
import json

with open('../.api_token.json') as f:
    creds = json.load(f)
    username = creds['user']
    token = creds['token']

# https://www.pythonanywhere.com/user/imwbs/files/home/imwbs/django-auth-app/db.sqlite3
response = requests.get(
    'https://www.pythonanywhere.com/api/v0/user/{username}/files/path/home/imwbs/django-auth-app/db.sqlite3'.format(
        username=username
    ),
    headers={'Authorization': 'Token {token}'.format(token=token)}
)

if response.status_code == 200:
    open('db.sqlite3', 'wb').write(response.content)
else:
    print('Got unexpected status code {}: {!r}'.format(response.status_code, response.content))