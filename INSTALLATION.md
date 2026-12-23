# Bootstrap a macOS box

Use the steps below to stand up a macOS box how I like it.

## Bootstrap up the environment

- Sign in and set the hostname.
  - Set hostname in system preferences.
  - Run `sudo scutil --set HostName hostname` in Terminal.
- Run a software update on the machine.
- Sign into iCloud.
- Sign into the App store.
- Install 1Password and sign in.
  - Security > Don't lock when screensaver activated.
- Install Dropbox and sign in.
  - Disable external drive and photo backups.
  - Notifications > Disable `New files synced` and `Edits to files`.
  - Go to finder and make the following folders available offline
    - `Backups`
    - `Documents`
    - `Library`
    - `Media/Images`.
    - `Code`.

Run the script below.

```sh
bash <(curl -s https://raw.githubusercontent.com/grassdog/dotfiles/main/bootstrap.sh)
```

You'll likely need to run it multiple times as it symlinks on Dropbox files which need time to be synced.

- Restart host to ensure all settings are in effect.
- Auth via `git-credentials-manager`.

## Services

Check the status of services via `brew services list`.

## Manual Steps

- Settings
  - Users and groups > Drag a new profile picture across
  - Internet Accounts
    - Add Work Google for email and calendar
    - Enable everything except keychain for iCloud
  - Accessibility > Display > Reduce transparency
  - Keyboard > Key repeat max and Delay to minimum
  - Keyboard > Modifier Keys > Set caps lock as control
  - Keyboard > Shortcuts > Spotlight > Change spotlight to `ctrl-space`
  - Keyboard > Shortcuts > Spotlight > Switch off show finder search window
  - Keyboard > Shortcuts > Mission Control > Disable all Mission Control key shortcuts
  - Desktop and Dock > Disable window tiling
- Raycast
  - Sign in and enable sync
  - Set shortcut to `cmd-space`
  - Install local extensions
    - Download my Github repo and run `./scripts/dev` while Raycast is running in each of the local plugins to install them.
- Safari
  - Under AutoFill settings disable usernames, passwords, contacts, and credit cards.
  - View > Show status bar.
  - Preferences > Advanced > Show full website address.
  - Enable extensions
  - Customise toolbar and remove cruft
- Moom
  - Run as faceless app
  - Launch at login
  - Import settings: https://manytricks.com/osticket/kb/faq.php?id=53
  - `defaults export com.manytricks.Moom ~/Desktop/Moom.plist` on source machine
  - `defaults import com.manytricks.Moom ~/Desktop/Moom.plist` on target machine
- Finder
  - Add ~/dev into Finder sidebar
  - New window opens in ~/Downloads
  - View > Customize toolbar > Add Airdrop icon to toolbar.
  - View > Show View Options > Resize columns to fit filenames.
- Karabiner Elements
  - Don't show icon in menu bar
  - Set caps lock to control in `System Preferences > Keyboard` for karabiner virtual keyboard
  - Map Fn keys on external keyboard to be Fn keys rather than media keys
- Mimestream
  - Add personal email accounts
  - Enable notifications in system settings and disable everything except app badge
- Sign out of iMessages and FaceTime
- Mail.app
  - Disable notifications
  - Preferences > New messages Sound > None
- Calendar.app
  - Notifications
    - Switch off badge.
    - Leave sound enabled.
  - Preferences > General > Default Calendar App - Set to Fantastical.
  - General > Days per week > 5
  - Alerts > Time to leave > off
  - Alerts > Show invitation messages > off
  - Alerts > Show shared calendar messages in notification centre > off
- Things
  - Install the Things Helper application for sharing across apps
  - Set shortcut for quick entry to `cmd-opt-space`
  - Set shortcut for quick entry with autofill to `⌃⌥⇧⌘space`.
  - Enable notifications but no badges
  - [Add MCP server](https://culturedcode.com/things/support/articles/8842121/)
- DayOne
  - Setup sync
  - No auto title
  - No selected formating menu
  - Disable reminders
- VSCode
  - Turn on setting sync (sign in via Github)
  - Install command line tools
- Zed
  - Install extensions: Alabaster, Alabaster Dark, Ruby, Dockerfile, HTML
- Spotify
  - Disable friend feed and notifcation of next song
- Keyboard Maestro
  - Import macro group from Backups
  - Disable Switcher macro group
- Copy across or clone projects into `~/dev`
- Cleanshot
  - Use default system key mappings.
- NepTunes
  - Set play/pause shortcut to `⌃⌥⇧⌘p`
  - Scrobble from Spotify is unchecked
  - Disable widget
- 1Password
  - Settings > Developer > Use the SSH Agent
  - Settings > Developer > Ask approval for each new Application
  - Settings > Developer > Remember key approval until 1Password quits
  - Settings > Developer > Display key names when authorizing connections
  - Settings > Developer > Open SSH URLs with Ghostty

# Optional stuff

- Install fonts from `~/Dropbox/Backups/Fonts/`
  - FiraCode Nerd Font Mono for Ghostty and IDEs at a minimum.
- WebCatalog
  - Install Gmail and Google calendar apps
  - Add work accounts
- Download Elgato Control Centre and Stream Deck from https://www.elgato.com/ww/en/s/downloads
  - Install plugins
    - Apple Music, Audio Mute, Audio Switcher, Control Center, MuteDeck, OSAScript, Shortcuts, Spotify, Volume Controller, Zoom
  - Import profile backup into Stream Deck from `~/Dropbox/Backups/StreamDeck`.
    - Find latest backup file and click it
    - (Or follow Instructions at https://help.elgato.com/hc/en-us/articles/360048424432-Elgato-Stream-Deck-How-to-Back-Up-and-Restore-Profiles-)
- Fantastical 3
  - Sign in with Apple
  - Add Work account
  - Add iCloud account (with app specific password)
  - Menu bar icon date and weekday
  - Defaults to last selected calendar and list
  - Default event is 30 minutes
  - Start week on Monday
  - Start week view on Today or selected day
  - Show 13 hours at a time
  - Days per week = 5
  - Day from 6am - 5pm
  - Show multi-day events in all-day section
  - Create three calendar sets: Everything, Work, and Personal
  - Appearance > App Icon Badge shows > Nothing
  - Enable notifications (no application badge though)
    - Show shared calendar notifications
    - Show notifications for all day tasks at 7am
    - Disable Show invitation messages in Notification Center
    - Disable drive time notifications
- Google Meet Web app via Chrome
  - Browse to Google Meet and install Chrome app from address bar (or copy across from ~/Applications)
- MuteDeck
  - Set global shortcut for Mute to `⌘⇧9`
  - Enable Browser extension.
- Download and install Webster's 1913 Dictionary
  - Instructions at https://github.com/cmod/websters-1913
- Create Last.fm web desktop app.
- ChatGPT
  - Set global shortcut to `⌥space`.
- Choosy
  - Set default browser
  - Start at login
  - Don't show in menu bar
  - Set browsers Chrome -> Arc -> Safari -> Google Meet
  - Import settings from ~/Dropbox/Backups/Choosy/behaviours.plist to ~/Library/Application Support/Choosy
- Seconds Pro
  - Set up periodic reminders while I'm in meetings.
- Install Photoshop from Adobe CC
- Install Topaz Photo AI
- Install Lightroom Classic from Adobe CC
  - Copy across Lightroom catalog and masters from USB backup
  - Manually copy across settings from previous install
  - Copy across Lightroom presets from backup into new location `~/Library/Application Support/Adobe/Lightroom/{Develop Preset,Export Presets,Filename Templates,Metadata Presets}`
  - Copy across Lightroom presets from backup into new location `~/Library/Application Support/Adobe/CameraRaw/Settings/*`
  - Restart Lightroom
  - Map Module > Import My Locations from backup
  - Pick `~/Dropbox/Photos/Lightroom/Backups` path in backup dialog when exiting Lightroom.
- Install Fuji Raw Studio
- Dash 3
  - Set up syncing to `~/Dropbox/Backups/Dash`
- Calibre
  - Preferences > Install plugin from file > `~/Dropbox/Backups/Calibre DRM plugins/KFX Input.zip`
  - Preferences > Install plugin from file > `~/Dropbox/Backups/Calibre DRM plugins/DeDRM_tools_6.6.1/DeDRM_calibre_plugin/DeDRM_plugin.zip`
