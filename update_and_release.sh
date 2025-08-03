#!/bin/bash

source server/venv/bin/activate
pip install -r requirements.txt
mise exec node@20 -- npm install && mise exec node@20 -- npm run build
sudo systemctl restart drafter
