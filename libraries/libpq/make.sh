PKGURL=https://ftp.postgresql.org/pub/source/v19.0/postgresql-19.0.tar.bz2
PKGHASH=afc57003aa54646c12c615bef88211cbf33766f8

package_download $PKGURL $PKGHASH

package_patch

if [ ! $SYS_PLATFORM = $SYS_HOSTPLATFORM ]; then
  EXTRACONF=--host=$SYS_ARCH
else
  EXTRACONF=
fi

export CFLAGS="$CFLAGS -DOPENSSL_NO_ENGINE -DFRONTEND"

package_configure $EXTRACONF --with-openssl --with-includes=$SYS_PREFIX/include --with-libraries=$SYS_PREFIX/lib --without-zlib --without-libcurl --without-readline --without-libxml --disable-nls --without-icu --without-python --without-perl --without-tcl --without-ldap --without-gssapi --disable-rpath

package_make MAKELEVEL=0 -C src/include
package_make MAKELEVEL=0 -C src/common
package_make MAKELEVEL=0 -C src/port
package_make MAKELEVEL=0 -C src/interfaces/libpq

assertfile ./src/interfaces/libpq/libpq.a
assertfile ./src/common/libpgcommon_shlib.a
assertfile ./src/port/libpgport_shblib.a
cp ./src/interfaces/libpq/libpq.a $SYS_PREFIX/lib
cp ./src/common/libpgcommon_shlib.a $SYS_PREFIX/lib
cp ./src/port/libpgport_shlib.a $SYS_PREFIX/lib
cp ./src/interfaces/libpq/libpq-fe.h $SYS_PREFIX/include
cp ./src/include/postgres_ext.h $SYS_PREFIX/include

package_cleanup

#eof
