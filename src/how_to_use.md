# Manual for CopyCommander2

## Usage

This Programm is orientated on the "Total Commander" application for Windows.

The main porpuse of this programm is copying and moveing files / directories, in a queue and beeing usable without the need of a mouse (at least all the usual operations).

The view with the blue bar is the active one. All keys and the buttons at the bottom work on the selected files of the active view, F5 and F6 copy / move them into the other view.

Click on a column header to sort by name, extension, size or date, a second click reverses the order.

### Progress and questions

While jobs are running, a progress bar is shown at the bottom of the main window. "Details" opens the job window with all waiting jobs, there you can pause or remove single jobs.

If a file already exists in the target folder, a dialog shows size and date of both files and asks what to do. If something goes wrong, the error dialog lists all files that could not be copied, moved or deleted. After solving the problem you can retry them.

A source file is only deleted (move), when its copy is complete. A canceled copy does not leave an incomplete file.

### Delete

By default you are asked before something is deleted and the files are moved to the recycle bin. If there is no recycle bin (e.g. network drives), the dialog tells that the files will be deleted permanently. Use SHIFT + F8 to skip the recycle bin. Both can be switched off in the settings.

### "open"

SHIFT + Return opens the selected file. If a programm is defined for the file extension in the settings, this one is used, otherwise the default programm of the operating system.

### "diff viewer" folder feature

Navigate to two different folders that you want to be synchronized. Press CTRL + S to open the diff viewer folder dialog.

![](../images/diff_example.png)


In the upcomming dialog you can see the suggestions by the programm for the copy jobs to make both folders "same". If a file exists on both sides, the newer one is suggested (same date -> the larger one).

By right click you can change the copy direction of the selected files, or disable copying (also available the key commands "N", "L", "R").

Files that exist only on one side can also be deleted ("Del left", "Del right"), this is shown with its own symbol. Before anything is deleted, you are asked once more.

### "sync" folder feature

When you want to sync a "source" folder to a "target" folder (e.g. update a backup). Press CTRL + L to open the sync folder dialog.

![](../images/sync_example.png)

First press "Scan and create report", nothing is changed by this. Then check the report and press "Apply lists to work queues" to start. Files that exist only in the target folder will be deleted, you are asked before.

"md5 compare" compares the content of files before they are treated as renamed. If disabled, the scan is faster, but a file in the target with the same size is treated as the renamed one.

All files and folders with a part of "Exclude" in their name or path are ignored on both sides (separated by ";", case sensitive).

If the scan finds something that would lead to deleting wrong files, it stops and lists the reasons in the report. Solve them, or add the folders to "Exclude". This happens if:
- a folder of the source is not readable, or a link in the source is broken, but there is a backup of it in the target
- the target contains a link to an other folder (the content of that folder would be deleted)
- a link points to one of its own parent folders

except "delete empty folders" all "work" that will be done is exportable as .csv (see backround)

### Keyboard commands

| Key | Description
| --- |  --- 
| F1 | Show all keys
| TAB | Select other view
| Insert | Select file and move to next (only works on Windows, Linux users use SHIFT + Arrow down)
| BACK | Move one folder up
| F2 | Rename selected file
| F5 | Add file's to copy queue
| F6 | Add file's to move queue
| F7 | Create new subfolder
| F8, Del | Delete file's (recycle bin)
| SHIFT + F8, SHIFT + Del | Delete file's permanently
| Return, double click | Navigate into subfolder, on a file: copy it to the other view, or open it (see settings)
| ESC | Skip actual user searching
| any letter, number, .. | Start user searching
| CTRL + A | Select all files in view
| CTRL + H | Toggle show / hide hidden files
| CTRL + L | Open Sync viewer
| CTRL + R | Reload view
| CTRL + S | Open Diff viewer
| CTRL + TAB | Swap left / right view
| SHIFT + Return | Open selected file

Drag and Drop exact one file from outside the programm into one of the listviews, will change the 
folderview to the desination of this file.

Drag and Drop more then one file from outside into one of the listviews, will put them on
the copy list, to copy them to the folder shown in the listview.

### The in app shortcutbuttons

If you want to use predefined loaddirectories enter the path into one of the edit fields and right 
click on that field to open the popup menu, than click "Add". If you want to delete one of the 
shortcut buttons right click on the button and choose delete.

## REST API

CopyCommander2 has support for the REST-API, with this support you can utilize CopyCommander2 from other applications to execute jobs and even control the application (zombiemode) via REST API.

| Command | Description |
| --- | --- |
| -enablerest | only if set, rest is enabled
| -restport=\<port> | sets the port of the rest server to \<port> (default is 8080)
| -restbind=\<address> | sets the local IPv4 address the REST server listens on (default is `127.0.0.1`)
| -restzombiemode | if set, the "zombie" commands are also enabled 

By default, the REST API is reachable only from the same machine. Using `-restbind`
with another interface address (or `-restbind=0.0.0.0` for all IPv4 interfaces)
can expose it to the network. The API has no authentication, and anyone who can
reach it can submit file jobs, including deletions. Only expose it where access
is restricted to trusted clients.

To see all supported commands see the [REST](rest.md) documentation

## License
see [here](https://github.com/PascalCorpsman/CopyCommander2/blob/main/license.md)

## Warranty
There is no warranty !
