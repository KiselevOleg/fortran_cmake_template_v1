set -e

mkdir -p external_dependencies
cd external_dependencies
if [ -d "Intel_oneMKL" ]; then
    echo "stdlib folder exists"
    cd ..
    exit 0
fi
mkdir Intel_oneMKL
cd Intel_oneMKL

python -m venv oneMKL
source ./oneMKL/bin/activate
pip install mkl-static
#pip install onemkl-sycl-blas
#pip install onemkl-sycl-lapack
#pip install mkl-devel
deactivate

cd ../..
