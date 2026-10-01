#!/usr/bin/env  bash
#
# To run tests manually, source this file with your build dir as an argument
# then you can run any of the files in the python/rpnpy/tdpack directory
# simply by doing
#
#   python3 <the_file>
#
# since its 'if __name__ == "__main__"' thing runs the doctests.
#


# TODO(don't use a thing form Phil's files) This package is necessary for all rpnpy subpackages
. r.load.dot /home/phc001/site7/MIG/ENV/rpnpy/4.3.0
. ssmuse-sh -x /home/phc001/Repositories/gitlab.science.gc.ca/RPN-SI/librmn-rpnpy/localinstall/

# TODO(Does it make sense to assume the compiler has been loaded, we don't know
# which one it is)

set -o errexit -o nounset
if (( $# < 1 )) ; then
    echo "ERROR: build_dir argument required"
    exit 1
fi

build_dir=$1 # Needed to find our built libtdpack.so

export CMCCONST=/home/smco502/datafiles/constants
export ATM_MODEL_DFILES=/fs/ssm/eccc/mrd/rpn/MIG/GEM/d/gem-data/gem-data_4.2.0/gem-data_4.2.0_all/share/data/dfiles

# Make the files available as a package
export PYTHONPATH=$(cd -P $(dirname $0)/../python/ && pwd):$PYTHONPATH

# Find the tdpack.so from our build dir
export LD_LIBRARY_PATH=${build_dir}/lib${LD_LIBRARY_PATH:+:${LD_LIBRARY_PATH}}

# Run the tests if not being sourced
if ! (return 0 2>/dev/null) ; then
    rpnpy_vgd_impl_dir=$(cd -P $(dirname $0)/../python/rpnpy_vgd_impl && pwd)
    had_failures=0
    for f in __init__.py base.py const.py ; do
        file=${rpnpy_vgd_impl_dir}/${f}
        printf "Running doctests from \e[96m${f}\e[0m\n"
        if python3 ${file} ; then
            printf "\e[1;32m $f ... success\e[0m\n"
        else
            printf "\e[1;31m $f ... failure\e[0m\n"
            had_failures=1
        fi
    done

    exit $had_failures
fi

