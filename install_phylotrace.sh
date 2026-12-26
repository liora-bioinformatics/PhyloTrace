#!/bin/bash
set -e
SCRIPT_DIR=$( cd -- "$( dirname -- "${BASH_SOURCE[0]}" )" &> /dev/null && pwd )
# environment.yml and the generated files are addressed relative to the repo.
cd "$SCRIPT_DIR"

echo -e "\e[36m"
cat << 'BANNER'
  ____  _           _       _____
 |  _ \| |__  _   _| | ___ |_   _| __ __ _  ___ ___
 | |_) | '_ \| | | | |/ _ \  | || '__/ _` |/ __/ _ \
 |  __/| | | | |_| | | (_) | | || | | (_| | (_|  __/
 |_|   |_| |_|\__, |_|\___/  |_||_|  \__,_|\___\___|
              |___/
BANNER
echo -e "\e[0m"
echo "cgMLST-based bacterial pathogen monitoring -- installer"
echo ""

# These characters break the Exec= line of the menu entry.
if [[ "$SCRIPT_DIR" == *[%\\\"\`\$]* ]]; then
    echo -e "\e[31mError: The folder path contains a special character that is not supported:\e[0m"
    echo "  $SCRIPT_DIR"
    echo 'Not supported: % \ " ` $'
    echo -e "\e[31mPlease move PhyloTrace to a folder without these characters and rerun this script. Nothing was installed.\e[0m"
    exit 1
fi

# Locate conda: prefer whatever is already on PATH, otherwise fall back to the
# two locations README's own install instructions produce (`conda init`
# writes its hook into ~/.bashrc, but that's only sourced by interactive
# shells -- this script may run non-interactively).
if ! command -v conda >/dev/null 2>&1; then
    for candidate in "$HOME/miniconda3" "$HOME/anaconda3"; do
        if [ -f "$candidate/etc/profile.d/conda.sh" ]; then
            # shellcheck disable=SC1091
            . "$candidate/etc/profile.d/conda.sh"
            break
        fi
    done
fi

if ! command -v conda >/dev/null 2>&1; then
    if [ -e "$HOME/miniconda3" ]; then
        echo -e "\e[31mError: Conda was not found, and $HOME/miniconda3 already exists but doesn't look like a working conda install.\e[0m"
        echo -e "\e[31mPlease check that directory manually -- it will not be touched or overwritten.\e[0m"
        exit 1
    fi

    if ! command -v curl >/dev/null 2>&1 && ! command -v wget >/dev/null 2>&1; then
        echo -e "\e[31mError: Neither curl nor wget is installed. Please install one of them first:\e[0m"
        echo "To install wget:"
        echo "  Ubuntu/Debian:  sudo apt install wget"
        echo "  Arch Linux:     sudo pacman -S wget"
        echo "  RHEL/Fedora:    sudo dnf install wget"
        echo "To install curl:"
        echo "  Ubuntu/Debian:  sudo apt install curl"
        echo "  Arch Linux:     sudo pacman -S curl"
        echo "  RHEL/Fedora:    sudo dnf install curl"
        exit 1
    fi

    echo "Conda not found. Installing Miniconda ..."
    # One fixed release, checked against the SHA-256 that
    # https://repo.anaconda.com/miniconda/ lists for it. Update both together.
    MINICONDA_VERSION="py312_26.10.0-0"
    case "$(uname -m)" in
        x86_64) MINICONDA_SHA256="51e619f0facac44e9c51a5dff6c93d28724addbddf45564a02868af93fe33a67" ;;
        aarch64) MINICONDA_SHA256="2b146d9aa54d1a84b759ca5310b321279f7b67a57ba227029391a40aef2f328f" ;;
        *)
            echo -e "\e[31mError: There is no Miniconda installer for $(uname -m).\e[0m"
            exit 1
            ;;
    esac
    MINICONDA_URL="https://repo.anaconda.com/miniconda/Miniconda3-$MINICONDA_VERSION-Linux-$(uname -m).sh"
    if command -v curl >/dev/null 2>&1; then
        curl -fsSL "$MINICONDA_URL" -o "$HOME/miniconda.sh" || rm -f "$HOME/miniconda.sh"
    else
        wget -q "$MINICONDA_URL" -O "$HOME/miniconda.sh" || rm -f "$HOME/miniconda.sh"
    fi
    if [ ! -s "$HOME/miniconda.sh" ]; then
        echo -e "\e[31mError: Failed to download the Miniconda installer.\e[0m"
        exit 1
    fi
    if ! echo "$MINICONDA_SHA256  $HOME/miniconda.sh" | sha256sum -c --quiet -; then
        echo -e "\e[31mError: The Miniconda installer is not the expected file. It was not run.\e[0m"
        rm "$HOME/miniconda.sh"
        exit 1
    fi
    # No -b: run interactively so the user reads and accepts the license/ToS themselves.
    INSTALL_STATUS=0
    bash "$HOME/miniconda.sh" || INSTALL_STATUS=$?
    rm "$HOME/miniconda.sh"
    if [ $INSTALL_STATUS -ne 0 ] || [ ! -f "$HOME/miniconda3/etc/profile.d/conda.sh" ]; then
        echo -e "\e[31mError: Miniconda installation was not completed (license declined or install failed).\e[0m"
        exit 1
    fi

    # shellcheck disable=SC1091
    . "$HOME/miniconda3/etc/profile.d/conda.sh"
    SHELL_NAME="$(basename "${SHELL:-bash}")"
    conda init "$SHELL_NAME" >/dev/null 2>&1 || conda init bash
    conda config --set auto_activate false

    echo ""
    echo -e "\e[33mMiniconda was just installed.\e[0m"
fi

CONDA_PATH="$(conda info --base)/bin/conda"
eval "$("$CONDA_PATH" shell.bash hook)"

echo "Conda detected. Continuing script..."

ENV_STATUS=0
if conda env list | awk '{print $1}' | grep -qx "PhyloTrace"; then
  echo "Environment PhyloTrace already exists. Updating the environment..."
  conda env update -f environment.yml || ENV_STATUS=$?
else
  echo "Environment PhyloTrace does not exist. Creating the environment..."
  # Not "conda create -f": older conda reads the file name as a package name.
  conda env create -f environment.yml || ENV_STATUS=$?
fi

if [ $ENV_STATUS -ne 0 ]; then
    echo -e "\e[31mError: Setting up the PhyloTrace conda environment failed (see above -- a declined channel Terms of Service can cause this).\e[0m"
    exit 1
fi

conda activate PhyloTrace

# Generate PhyloTrace Desktop Entry
cat > PhyloTrace.desktop << EOF
[Desktop Entry]
Name=PhyloTrace
Comment=cgMLST-based bacterial pathogen monitoring (Beta)
Exec="$SCRIPT_DIR/run_phylotrace.sh"
Icon=PhyloTrace_flat
Terminal=false
Type=Application
Categories=Education
EOF

# Generate PhyloTrace run script
cat > run_phylotrace.sh << EOF
#!/bin/bash
SCRIPT_DIR=$(printf %q "$SCRIPT_DIR")
CONDA_PATH=$(printf %q "$CONDA_PATH")
EOF

cat >> run_phylotrace.sh << 'EOF'
# Activate conda
eval "$("$CONDA_PATH" shell.bash hook)"
conda activate PhyloTrace

# The app dir must also be R's working directory: .Rprofile (box.path, the
# default browser option, ...) is only sourced from the process's cwd at
# startup, not from wherever this script happens to be invoked from.
cd "$SCRIPT_DIR" || exit 1
mkdir -p "$HOME/.local/share/phylotrace/logs"

# R_BROWSER picks the browser shiny opens on launch. Respect a caller-set
# value; on WSL default to wslview (xdg-open doesn't work there); everywhere
# else leave it unset and let .Rprofile's own xdg-open default apply.
if [ -z "$R_BROWSER" ] && [[ $(uname -r) == *"microsoft"* ]]; then
    export R_BROWSER=wslview
fi

Rscript -e "shiny::runApp(launch.browser = getOption('phylotrace.launch_browser'))" > "$HOME/.local/share/phylotrace/logs/last_session.log" 2>&1
EOF

# Generate PhyloTrace uninstall script. Miniconda itself is left alone: it may
# predate PhyloTrace or be used by other environments.
cat > uninstall_phylotrace.sh << EOF
#!/bin/bash
SCRIPT_DIR=$(printf %q "$SCRIPT_DIR")
CONDA_PATH=$(printf %q "$CONDA_PATH")
EOF

cat >> uninstall_phylotrace.sh << 'EOF'
echo "PhyloTrace uninstaller"
echo ""

if [ -x "$CONDA_PATH" ]; then
    eval "$("$CONDA_PATH" shell.bash hook)"
    if conda env list | awk '{print $1}' | grep -qx "PhyloTrace"; then
        echo "Removing conda environment PhyloTrace ..."
        conda env remove -n PhyloTrace -y
    else
        echo "Conda environment PhyloTrace not found, skipping."
    fi
else
    echo "Conda not found at $CONDA_PATH, skipping environment removal."
fi

echo "Removing desktop entry and icons ..."
rm -f "$HOME/.local/share/applications/PhyloTrace.desktop"
for size in 48x48 64x64 256x256 512x512 scalable; do
    rm -f "$HOME/.local/share/icons/hicolor/$size/apps/PhyloTrace_flat.png"
done
gtk-update-icon-cache -f "$HOME/.local/share/icons/hicolor/" 2>/dev/null || true
update-desktop-database "$HOME/.local/share/applications" 2>/dev/null || true

# App state (state.json) and logs. The local database lives wherever it was
# chosen in the app and is never touched here.
if [ -d "$HOME/.local/share/phylotrace" ]; then
    read -r -p "Also delete app settings and logs in $HOME/.local/share/phylotrace? [y/N] " answer
    if [[ "$answer" =~ ^[Yy]$ ]]; then
        rm -rf "$HOME/.local/share/phylotrace"
        echo "Removed $HOME/.local/share/phylotrace"
    else
        echo "Kept $HOME/.local/share/phylotrace"
    fi
fi

rm -f "$SCRIPT_DIR/run_phylotrace.sh" "$SCRIPT_DIR/uninstall_phylotrace.sh"

echo ""
echo "PhyloTrace uninstalled. The source folder $SCRIPT_DIR was not deleted;"
echo "remove it manually if you no longer need it."
EOF

# Setting up the Desktop Icon
mkdir -p "$HOME/.local/share/applications"
mkdir -p "$HOME/.local/share/icons/hicolor"/{48x48,64x64,256x256,512x512,scalable}/apps
mkdir -p "$HOME/.local/share/phylotrace/logs"
mv "$SCRIPT_DIR/PhyloTrace.desktop" "$HOME/.local/share/applications"
# Copy icons to appropriate sizes
cp "$SCRIPT_DIR/app/static/images/PhyloTrace_flat_48.png" "$HOME/.local/share/icons/hicolor/48x48/apps/PhyloTrace_flat.png"
cp "$SCRIPT_DIR/app/static/images/PhyloTrace_flat_64.png" "$HOME/.local/share/icons/hicolor/64x64/apps/PhyloTrace_flat.png"
cp "$SCRIPT_DIR/app/static/images/PhyloTrace_flat_256.png" "$HOME/.local/share/icons/hicolor/256x256/apps/PhyloTrace_flat.png"
cp "$SCRIPT_DIR/app/static/images/PhyloTrace_flat_512.png" "$HOME/.local/share/icons/hicolor/512x512/apps/PhyloTrace_flat.png"
# Use 512x512 for scalable/apps
cp "$SCRIPT_DIR/app/static/images/PhyloTrace_flat_512.png" "$HOME/.local/share/icons/hicolor/scalable/apps/PhyloTrace_flat.png"
# Update icon cache
gtk-update-icon-cache -f "$HOME/.local/share/icons/hicolor/" 2>/dev/null || true
chmod 700 "$SCRIPT_DIR/run_phylotrace.sh" "$SCRIPT_DIR/uninstall_phylotrace.sh"

echo ""
echo "PhyloTrace installed. Launch it from your applications menu, or run:"
echo "  $SCRIPT_DIR/run_phylotrace.sh"
