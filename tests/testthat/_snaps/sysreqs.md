# system requirements are reported as expected

    Code
      . <- renv_sysreqs_check(sysreqs, FALSE)
    Output
      The following required system packages are not installed:
      - blender  [required by <unknown>]
      The R packages depending on these system packages may fail to install.
      
      An administrator can install these packages with:
      - sudo <install> blender
      

# system requirements for alternate distributions are reported

    Code
      . <- sysreqs(packages, source = "crandb", recursive = FALSE, distro = "redhat:8")
    Output
      sudo dnf install -y https://dl.fedoraproject.org/pub/epel/epel-release-latest-8.noarch.rpm
      sudo subscription-manager repos --enable codeready-builder-for-rhel-8-$(arch)-rpms
      sudo dnf install -y ImageMagick-c++-devel
      sudo dnf install -y ImageMagick-devel
      sudo dnf install -y tesseract-devel

# the pre-install commands in the rules database are elevated as expected

    Code
      writeLines(renv_sysreqs_sudo_shell(commands))
    Output
      sudo sh -c "[ \$(which google-chrome) ] || DEBIAN_FRONTEND='noninteractive' apt-get install -y /tmp/google-chrome.deb"
      sudo sh -c '[ $(which google-chrome) ] || apt-get install -y gnupg curl'
      sudo sh -c '[ $(which google-chrome) ] || curl -fsSL -o /tmp/google-chrome.deb https://dl.google.com/linux/direct/google-chrome-stable_current_amd64.deb'
      sudo sh -c '[ $(which google-chrome) ] || curl -fsSL -o /tmp/google-chrome.rpm https://dl.google.com/linux/direct/google-chrome-stable_current_x86_64.rpm'
      sudo sh -c '[ $(which google-chrome) ] || yum install -y /tmp/google-chrome.rpm'
      sudo add-apt-repository -y ppa:cran/libgit2
      sudo add-apt-repository -y ppa:ubuntugis/ppa
      sudo add-apt-repository -y ppa:xtradeb/apps
      sudo apk add udunits-dev --repository=https://dl-cdn.alpinelinux.org/alpine/edge/community
      sudo apt-get install -y software-properties-common
      sudo apt-get update
      curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh -s -- --no-modify-path -y
      sudo dnf config-manager --set-enabled crb
      sudo dnf config-manager --set-enabled powertools
      sudo dnf install -y --nogpgcheck https://mirrors.rpmfusion.org/free/el/rpmfusion-free-release-$(rpm -E %rhel).noarch.rpm https://mirrors.rpmfusion.org/nonfree/el/rpmfusion-nonfree-release-$(rpm -E %rhel).noarch.rpm
      sudo dnf install -y dnf-plugins-core
      sudo dnf install -y epel-release
      sudo dnf install -y https://dl.fedoraproject.org/pub/epel/epel-release-latest-10.noarch.rpm
      sudo dnf install -y https://dl.fedoraproject.org/pub/epel/epel-release-latest-8.noarch.rpm
      sudo dnf install -y https://dl.fedoraproject.org/pub/epel/epel-release-latest-9.noarch.rpm
      sudo sh -c 'rpm -q epel-release || yum install -y epel-release'
      sudo sh -c 'rpm -q epel-release || yum install -y https://archives.fedoraproject.org/pub/archive/epel/6/x86_64/epel-release-6-8.noarch.rpm'
      sudo sh -c 'rpm -q epel-release || yum install -y https://archives.fedoraproject.org/pub/archive/epel/7/x86_64/Packages/e/epel-release-7-14.noarch.rpm'
      sudo subscription-manager repos --enable codeready-builder-for-rhel-10-$(arch)-rpms
      sudo subscription-manager repos --enable codeready-builder-for-rhel-8-$(arch)-rpms
      sudo subscription-manager repos --enable codeready-builder-for-rhel-9-$(arch)-rpms
      sudo yum install -y --nogpgcheck https://mirrors.rpmfusion.org/free/el/rpmfusion-free-release-$(rpm -E %rhel).noarch.rpm https://mirrors.rpmfusion.org/nonfree/el/rpmfusion-nonfree-release-$(rpm -E %rhel).noarch.rpm
      sudo yum install -y epel-release
      sudo yum install -y which
      sudo zypper --gpg-auto-import-keys refresh
      sudo sh -c 'zypper repos openSUSE_Backports_SLE-12 || zypper addrepo https://download.opensuse.org/repositories/openSUSE:/Backports:/SLE-12/standard/openSUSE:Backports:SLE-12.repo'

