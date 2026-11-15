set -e

mkdir -p external_dependencies
cd external_dependencies
if [ -d "stdlib" ]; then
    echo "stdlib folder exists"
    cd ..
    exit 0
fi
git clone https://github.com/fortran-lang/stdlib
cd stdlib

python -m venv .venv
source ./.venv/bin/activate
pip install fypp
cmake -G Ninja -B build
cmake --build build
cmake --install build --prefix ./install
deactivate

cd ../..
