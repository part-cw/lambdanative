PKGURL=https://github.com/libjpeg-turbo/libjpeg-turbo/releases/download/3.2.1/libjpeg-turbo-3.2.1.tar.gz
PKGHASH=8713ea9302966e47c639c3efbad9cff3ba9e8868

package_download $PKGURL $PKGHASH

package_patch

package_cmake -DENABLE_STATIC=ON -DENABLE_SHARED=OFF

package_cmake_build

package_cmake_install

package_cleanup

#eof
