#!/bin/bash

set -xe

CUDA_PIN=$1
CUDA_DEB=$2
CUDA_TOOLKIT=$3
CUDA_ID=$4
CUDNN_DEB=$5
CUDNN_PACKAGE=$6
CUDNN_ID=$7
OTP_VERSION=$8
ELIXIR_VERSION=$9
TRIPLET=${10}
GITHUB_REF=${11}

download_installer() {
    local download_attempt download_status
    for download_attempt in 1 2 3 4 5; do
        if curl -fSL --retry 5 --retry-delay 10 -C - "$1" -o "$2"; then
            return 0
        else
            download_status=$?
        fi
        # curl's --retry does not cover truncated transfers or TLS receive errors.
        case "${download_status}" in
            18|56) ;;
            *) return "${download_status}" ;;
        esac
        if [ "${download_attempt}" -lt 5 ]; then
            sleep 10
        fi
    done
    return "${download_status}"
}

export LANG=en_US.UTF-8 LANGUAGE=en_US:en LC_ALL=en_US.UTF-8 DEBIAN_FRONTEND=noninteractive
DEBIAN_FRONTEND=noninteractive apt-get update && \
    DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends \
    build-essential gcc g++ make autoconf m4 libncurses5-dev libssl-dev \
    cmake make ninja-build git wget ca-certificates libtinfo5 \
    automake autoconf pkg-config bc unzip zip curl gzip python3 libeigen3-dev \
    locales libtool libtool-bin libopenblas-dev libfreetype-dev \
    libgstreamer1.0-dev libgstreamer-plugins-base1.0-dev libgstreamer-plugins-bad1.0-dev \
    gstreamer1.0-plugins-base gstreamer1.0-plugins-good gstreamer1.0-plugins-bad gstreamer1.0-plugins-ugly \
    gstreamer1.0-libav gstreamer1.0-tools gstreamer1.0-x gstreamer1.0-alsa gstreamer1.0-gl gstreamer1.0-gtk3 \
    gstreamer1.0-qt5 gstreamer1.0-pulseaudio sudo
echo "LC_ALL=en_US.UTF-8" >> /etc/environment
echo "en_US.UTF-8 UTF-8" >> /etc/locale.gen
echo "LANG=en_US.UTF-8" > /etc/locale.conf
locale-gen en_US.UTF-8

curl -fSL --retry 5 --retry-delay 10 "${CUDA_PIN}" -o cuda.pin
mv cuda.pin /etc/apt/preferences.d/cuda-repository-pin-600
download_installer "${CUDA_DEB}" cuda.deb
sudo dpkg -i cuda.deb
sudo cp /var/cuda-repo-*/cuda-*-keyring.gpg /usr/share/keyrings/
sudo apt-get update
sudo apt-get -y install "${CUDA_TOOLKIT}"
sudo rm -rf cuda.deb

download_installer "${CUDNN_DEB}" cudnn.deb
sudo dpkg -i cudnn.deb
sudo cp /var/cudnn-local-repo-*/cudnn-*-keyring.gpg /usr/share/keyrings/
sudo apt-get update
sudo apt-get -y install "${CUDNN_PACKAGE}"
sudo rm -rf cudnn.deb

export PATH="/usr/local/cuda/bin:${PATH}"

# the cuda-toolkit package ships libcuda only as a stub under lib64/stubs, which
# find_library does not search, so opencv_cudacodec fails to configure. Symlink
# it to a standard path; the real driver resolves at runtime on the user's box.
CUDA_STUB=$(find /usr/local/cuda* -name libcuda.so -path '*stubs*' 2>/dev/null | head -1)
sudo ln -sf "${CUDA_STUB}" "/usr/lib/${TRIPLET}/libcuda.so"
sudo ln -sf "${CUDA_STUB}" "/usr/lib/${TRIPLET}/libcuda.so.1"
sudo ldconfig

# run from the mounted workspace so ./cache persists via the host's actions/cache
cd /work
mkdir -p ./cache/otp
OTP_TARBALL="./cache/otp/otp-v${OTP_VERSION}-${TRIPLET}.tar.gz"
[ -f "${OTP_TARBALL}" ] || curl -fSL --retry 5 --retry-delay 10 "https://github.com/cocoa-xu/otp-build/releases/download/v${OTP_VERSION}/otp-${TRIPLET}.tar.gz" -o "${OTP_TARBALL}"
export ROOT_DIR="$(pwd)"
cd ./cache/otp
tar -xzf "otp-v${OTP_VERSION}-${TRIPLET}.tar.gz"
cd "${ROOT_DIR}"

ELIXIR_VERSION="1.17.3"
export PATH="$(pwd)/./cache/otp/usr/local/bin:$(pwd)/./cache/elixir/elixir-${ELIXIR_VERSION}/bin:${PATH}"
export ERL_ROOTDIR="$(pwd)/./cache/otp/usr/local/lib/erlang"
mkdir -p ./cache/elixir
ELIXIR_TARBALL="./cache/elixir/elixir-${ELIXIR_VERSION}.tar.gz"
[ -f "${ELIXIR_TARBALL}" ] || curl -fSL --retry 5 --retry-delay 10 "https://github.com/elixir-lang/elixir/archive/refs/tags/v${ELIXIR_VERSION}.tar.gz" -o "${ELIXIR_TARBALL}"
cd ./cache/elixir
tar -xzf "elixir-${ELIXIR_VERSION}.tar.gz"
cd "elixir-${ELIXIR_VERSION}"
make -j$(nproc) install

cd "${ROOT_DIR}"
mix local.hex --force
mix local.rebar --force

export MIX_ENV=prod NIF_VERSION="2.16" EVISION_PREFER_PRECOMPILED="false" EVISION_GENERATE_LANG="erlang,elixir" EVISION_ENABLE_CUDA="true" EVISION_ENABLE_CONTRIB="true"
cd /work
mix deps.get
mix compile

export PKG_NAME="evision-nif_${NIF_VERSION}-${TRIPLET}-contrib-cuda${CUDA_ID}-cudnn${CUDNN_ID}-${GITHUB_REF##*/v}"
mkdir -p "${PKG_NAME}"

export PRIV_DIR="$(pwd)/_build/${MIX_ENV}/lib/evision/priv"
[ ! -f .github/scripts/check-elf-alignment.py ] || python3 .github/scripts/check-elf-alignment.py "${PRIV_DIR}"
mv "${PRIV_DIR}/include" /tmp/include
cp -a "${PRIV_DIR}" "${PKG_NAME}"
cp -a lib/generated "${PKG_NAME}/elixir_generated"
cp -a src/generated "${PKG_NAME}/erlang_generated"
tar -czf "${PKG_NAME}.tar.gz" "${PKG_NAME}"
rm -rf "${PKG_NAME}"
ls -lah "${PKG_NAME}.tar.gz"
mkdir -p artifacts
mv "${PKG_NAME}.tar.gz" artifacts
cd artifacts
sha256sum "${PKG_NAME}.tar.gz" | tee "${PKG_NAME}.tar.gz.sha256"
sudo chmod a+rw "${PKG_NAME}.tar.gz" "${PKG_NAME}.tar.gz.sha256"
