---
description: "How to download and install cpdf, the PDF command line tools, on Windows, macOS and Linux, and check that the installation works."
---

# Installation

Cpdf is a command-line program. It has no windows or menus, and nothing useful
happens if you double-click it.

Cpdf is a single executable file, `cpdf` (`cpdf.exe` on Windows), with no other
dependencies. To install it, copy it to a folder where the terminal looks for
programs, so that the command `cpdf` works from any folder. Of course, for
experimentation, you can just put it in the current directory with your work
files.

If you don't know how to do this, see the instructions for each platform below.

## Downloading

Binaries are available from
[https://github.com/coherentgraphics/cpdf-binaries](https://github.com/coherentgraphics/cpdf-binaries).

There is one folder for each platform:

| Folder              | For
| ------------------- | ---
| `Windows-64bit`     | Almost all Windows PCs
| `Windows-32bit`     | Older 32-bit Windows
| `MacOS-ARM`         | Macs with Apple silicon (M1 and later)
| `MacOS-Intel`       | Macs with Intel processors
| `Linux-Intel-64bit` | Most Linux PCs
| `Linux-ARM-64bit`   | 64-bit ARM Linux
| `Linux-Intel-32bit` | Older 32-bit Linux PCs

Cpdf may also be available from your system's package manager (for example
`brew install cpdf`, `winget install cpdf` or `apt-get install cpdf`), which
installs it for you. The rest of this chapter describes installing the
binaries by hand.

## Windows

First, make a folder for Cpdf, such as `C:\Program Files\cpdf` or, without
administrator rights, a folder `bin` in your home folder
(`C:\Users\<name>\bin`). Copy `cpdf.exe` from the `Windows-64bit` or
`Windows-32bit` folder into it.

Windows marks downloaded files as coming from the internet, and may then show
a "Windows protected your PC" or "Open File – Security Warning" dialog when
Cpdf is run. To prevent this, right-click `cpdf.exe`, choose **Properties**,
tick **Unblock** at the bottom of the **General** tab, and click **OK**. (If
the dialog appears anyway, click **More info** and then **Run anyway**.) The
PowerShell command `Unblock-File` does the same job.

Next, add the folder to your `PATH`, so that Windows can find Cpdf:

1. Click **Start**, type `environment variables`, and choose **Edit
   environment variables for your account**.
2. Select **Path** under **User variables** and click **Edit**.
3. Click **New**, type the folder name (for example
   `C:\Program Files\cpdf`), and click **OK** in each window.

Open a new Command Prompt or PowerShell window (click **Start** and type
`cmd`), since windows already open do not see the change, and type:

    cpdf -version

## macOS

Open the Terminal application (in **Applications** → **Utilities**). Type
`cd` followed by a space, drag the `MacOS-ARM` or `MacOS-Intel` folder onto
the Terminal window, and press Return. Then copy the file to
`/usr/local/bin`, typing your password when asked:

    sudo mkdir -p /usr/local/bin
    sudo cp cpdf /usr/local/bin/

Now type `cpdf -version`. The executable is signed, but not notarized by
Apple, so the first time you run a downloaded copy macOS may refuse with a
message such as "Apple could not verify 'cpdf' is free of malware" or "cpdf
cannot be opened because the developer cannot be verified". Click **Done** or
**Cancel** (not **Move to Trash**), then:

1. Open **System Settings** (**System Preferences** on older versions) and go
   to **Privacy & Security**.
2. Scroll down to the **Security** section, where there is a note that `cpdf`
   was blocked. Click **Open Anyway** (on older versions, **Allow Anyway**).
3. Run `cpdf -version` again. If asked, click **Open Anyway** or **Open** and
   give your password.

Alternatively, remove the quarantine mark which macOS attaches to downloaded
files, and the warning will not appear at all:

    sudo xattr -d com.apple.quarantine /usr/local/bin/cpdf

## Linux

Open a terminal in the folder for your platform, and copy the file to
`/usr/local/bin`:

    chmod +x cpdf
    sudo cp cpdf /usr/local/bin/

If you do not have administrator rights, copy it to `~/.local/bin` instead
(creating that folder if need be), and make sure that folder is on your
`PATH`. Check the installation by typing:

    cpdf -version
