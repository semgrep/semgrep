rev > out.txt <<< hello
cat > out.txt 2>&1 <<< "$x"
if grep -q a > /dev/null <<< "$x"; then echo found; fi
cat <<< "$x" > out.txt
