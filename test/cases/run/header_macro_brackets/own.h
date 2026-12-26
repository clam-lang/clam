#define FIRST 1
#define BEGIN {
#define END }
#define OPEN (
#define CLOSE )
#define INDEX [
#define DIGRAPH <%
#define CROSSED (1]
#define ESCAPE 1); } int escaped(void) { return (2
#define USES_BEGIN BEGIN
#define USES_USER USES_BEGIN
#define WITH_PARAMETER(x) { x
#define USES_CALL WITH_PARAMETER(1)
#define INITIALIZER { 1, 2 }
#define QUOTED "({["
#define CHARACTER '('
#define LITERAL (((int[]){ 1, 2 })[1])
#define SPLIT \
(1 + \
  (2 \
))
#define SPLIT_BEGIN \
{
#define REDEFINED {
#undef REDEFINED
#define REDEFINED 5
static int calls;
static int count(void) { return ++calls; }
#define COUNT (count(), 7)
#define ZERO 0
#define ZLAST "last"
