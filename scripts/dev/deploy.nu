cd ($env.FILE_PWD | path join ../.. | path expand)
cargo build
cp -f target/debug/typr ~/sh/typr.new
mv -f ~/sh/typr.new ~/sh/typr
