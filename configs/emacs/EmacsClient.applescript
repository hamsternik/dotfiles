-- Emacs Client.app: a macOS frontend for the Emacs daemon (org.gnu.emacs.daemon).
-- Built by `make install-emacs-client-app' into /Applications/Emacs Client.app.
-- Launch: focus an existing GUI frame, or open a new one.
-- Open files (drop on the icon, "Open With"): visit them in the daemon.

use AppleScript version "2.4"
use framework "AppKit"
use scripting additions

property emacsclient : "/Applications/Emacs.app/Contents/MacOS/bin/emacsclient"
property daemonLabel : "org.gnu.emacs.daemon"

-- Focus the first GUI frame; print t when one exists, nil otherwise.
property focusElisp : "(let ((f (seq-find (lambda (f) (eq (framep f) 'ns)) (frame-list)))) (when f (select-frame-set-input-focus f) t))"

on ensureDaemon()
	try
		do shell script quoted form of emacsclient & " -e t"
	on error
		-- No server: ask launchd to start the daemon, then wait for its socket.
		do shell script "launchctl kickstart gui/$(id -u)/" & daemonLabel
		repeat 60 times
			delay 0.5
			try
				do shell script quoted form of emacsclient & " -e t"
				return
			end try
		end repeat
		error "The Emacs daemon did not start. See /tmp/" & daemonLabel & ".err.log"
	end try
end ensureDaemon

-- Focus a GUI frame; return true when one exists.
on focusFrame()
	set frameFound to do shell script quoted form of emacsclient & " -e " & quoted form of focusElisp
	return frameFound is "t"
end focusFrame

-- Bring the daemon's process to the front. Since macOS 14, a background app
-- cannot take the focus by itself, so this app (frontmost after a Spotlight or
-- Dock launch) gives the focus to Emacs before it quits.
on activateDaemon()
	set daemonPid to (do shell script quoted form of emacsclient & " -e '(emacs-pid)'") as integer
	set emacsApp to current application's NSRunningApplication's runningApplicationWithProcessIdentifier:daemonPid
	if emacsApp is missing value then return
	try
		-- macOS 14+: hand the activation over to Emacs.
		current application's NSApplication's sharedApplication()'s yieldActivationToApplication:emacsApp
	end try
	emacsApp's activateWithOptions:(current application's NSApplicationActivateAllWindows)
end activateDaemon

on run
	ensureDaemon()
	if not focusFrame() then
		do shell script quoted form of emacsclient & " -c -n"
	end if
	activateDaemon()
end run

on open theFiles
	ensureDaemon()
	set paths to ""
	repeat with f in theFiles
		set paths to paths & " " & quoted form of POSIX path of f
	end repeat
	if focusFrame() then
		do shell script quoted form of emacsclient & " -n" & paths
	else
		do shell script quoted form of emacsclient & " -c -n" & paths
	end if
	activateDaemon()
end open
