# Coding Club Workshop - Rmarkdown
# Learning Rmarkdown
# Written by Matt Prill 01/10/22 University of Edinburgh
# prill.mattfb@gmail.com

# Calling the package ----

install.packages("rmarkdown") 
library(rmarkdown)

# Creating a Rmarkdown file ----
# File > New File > Rmarkdown

# / is used when making a folder in the repo

# GitHub etiquette ----
# Make file paths concise and understandable
# Do not use odd characters as it can cause conflict between mac and windows
# Always pull before pushing to have most recent version of the code

# Commit-pull-push workflow can be embedded in rstudio with 'projects' > version control
# Always pull before push
# Use 'history' on files to see past changes

# Setting up a project with github ----
# Make repository on git
# Code > copy link (HTTPS)
# Open Rstudio 
# File > New project > Version control > Git
# Paste link
# Git tab in environment
# More > Shell
# Search GitBash on laptop apps
# Copy the following code 

# git config --global user.email your_email@example.com
# Add the email with which you registered on GitHub and click Enter

# git config --global user.name "Your GitHub Username"
# Add your GitHub username and click Enter

# Editing and saving files to git ----
# Click the file to edit in file browser tab (bottom left)
# Edit and save file as wished
# Click git and the file in the environment
# Select file (staged) (It will have an 'M' next to it if modified)
# Click commit 
# Add commit message to say what the edit was briefly and click commit
# Pull 
# Push
# Close

# Interacting with git via terminal ----
# Tools -> Terminal -> New Terminal 
# mkdir ~/Documents/git_test (makes directory)
# cd ~/Documents/git_test make directory (changes directory
# git init (make folder in git repo)
# touch README.md
# touch .gitignore
# touch test.R
# git add README.md ()
# git status (check which files are staged)
# git commit -m "Your commit message here" (commint a verison)
# git remote add origin <HTTPS_LINK>
# git push -u origin main
# git add <FILE> (Edit file)
# git commit
# git pull
# git push


# 