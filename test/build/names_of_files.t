Two files of one name are told apart by their paths from the directory that has
both. That does not depend on how the main file is named, also if a file is
outside the directory that the compiler runs in.

  $ mkdir -p app/ui shared
  $ cat > app/ui/node.clm <<EOF
  > type Node = struct { int value; };
  > EOF
  $ cat > shared/node.clm <<EOF
  > type Node = struct { int value; };
  > EOF
  $ cat > app/main.clm <<EOF
  > module ui = #include "ui/node";
  > module shared = #include "../shared/node";
  > void f(ui::Node* a) { shared::Node* b = a; }
  > int main() { return 0; }
  > EOF
  $ check() { clamc -fsyntax-only "$1" 2>&1 | grep -o 'expected `.*'; }
  $ check app/main.clm
  expected `shared/node::Node*`, found `app/ui/node::Node*`
  $ (cd app && check main.clm)
  expected `shared/node::Node*`, found `app/ui/node::Node*`
  $ (cd shared && check ../app/main.clm)
  expected `shared/node::Node*`, found `app/ui/node::Node*`
  $ check "$PWD/app/main.clm"
  expected `shared/node::Node*`, found `app/ui/node::Node*`
