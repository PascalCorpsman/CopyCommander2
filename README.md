CopyCommander is a tool for windows/linux to use queued file-copy/moves from one to another directory. It also allows two different synchronizings of files over two directories (diff viewer, sync).

![Overview](images/Overview.png)

A manual can be found [here](src/how_to_use.md).

## What needs to be done to compile CopyCommander2

To be able to compile the code you need the [Lazarus-IDE](https://www.lazarus-ide.org)

Inside Lazarus you need to install the following packages:
- L-Net from [almindor](https://github.com/almindor/lnet) or [PascalCorpsman](https://github.com/PascalCorpsman/lnet) use the online Packagemanager to install (recomended to use the PascalCorpsman version)

TAChart is also needed, but is already part of Lazarus.

Then open src/CopyCommander2.lpi and press compile, or use the command line:

```
lazbuild src/CopyCommander2.lpi
```

### Tests

The copy engine (src/ucopycommander.pas) has a console test. It only works on files below the temp directory, the exit code is the number of failed tests.

```
lazbuild tests/test_copyengine.lpi
tests/test_copyengine
```

## Direct download link

If you do not have Lazarus you can directly download the latest release from [here](https://github.com/PascalCorpsman/CopyCommander2/releases/latest).

> Linux users may need to chmod +x the executable.