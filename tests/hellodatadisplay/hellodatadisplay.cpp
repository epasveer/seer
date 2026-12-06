//
// hellodatadisplay.cpp
//
// Example data for Seer's DataDisplay Visualizer.
//
// Each section is a function that builds some data and then calls 'stop()'.
// breakpoints.seer puts a breakpoint on each 'stop()' line (marked 'STOP n').
// At each stop, open a 'Visualizer -> DataDisplay' and display the expressions named
// in the comments. Double-click pointers to follow them.
//
// Sections:
//
//   1. Scalars       ints, floats, chars, bools, enums, strings, char arrays.
//   2. Structs       Nested structs, unions, bitfields, arrays, 2D arrays, repeats.
//   3. Linked list   Built and then reversed one node per stop. Watch the arrows move.
//   4. Doubly linked A circular, doubly linked list. Shared structures and cycles.
//   5. Tree          A binary search tree. Use 'Layout'.
//   6. Pointers      Pointer to pointer, self pointer, pointer into an array,
//                    void*, function pointer, null pointers, array of pointers.
//   7. C++           Base classes, virtual functions, references, std::string,
//                    std::vector, std::map, std::unique_ptr.
//   8. Scope         A local that goes out of scope and comes back.
//   9. Aliases       A struct and its first member share an address.
//  10. Block scope   A local leaves its block and comes back into scope.
//  11. Same name     Two functions with a local of the same name.
//

#include <stdio.h>
#include <string.h>
#include <string>
#include <vector>
#include <map>
#include <memory>

//
// Every section stops here. The breakpoints are on the lines that call it,
// so the section's locals are in scope.
//
extern "C" __attribute__((noinline)) void stop (const char* section) {
    asm volatile("" : : "r"(section) : "memory");
}

// ---------------------------------------------------------------
// 1. Scalars
//
//    Display: i, u, l, f, d, c, b, color, str, buffer, empty
//
//    Each is a one-row display. 'str' is a pointer (blue). Double-click
//    it to display '*str' (the first char). 'buffer' and 'empty' show
//    runs of '\000' as <repeats N times>.
// ---------------------------------------------------------------

enum Color { RED, GREEN, BLUE };

void section_scalars () {

    int                 i      = -42;
    unsigned int        u      = 42;
    long                l      = 1234567890123L;
    float               f      = 3.14159f;
    double              d      = 2.718281828459045;
    char                c      = 'A';
    bool                b      = true;
    Color               color  = GREEN;
    const char*         str    = "Hello, DataDisplay";
    char                buffer[16] = {0};
    char                empty[8] = {0};

    strcpy(buffer, "abc, def");

    stop("scalars");                                            // STOP 1

    // Change some values. With 'Auto' on, the changed rows are highlighted.
    i     = 7;
    color = BLUE;
    str   = "Changed";
    buffer[0] = 'X';

    stop("scalars changed");                                    // STOP 2

    (void)i; (void)u; (void)l; (void)f; (void)d; (void)c; (void)b; (void)color; (void)str; (void)empty;
}

// ---------------------------------------------------------------
// 2. Structs
//
//    Display: rect, shape, cfg, people, grid, zeros
//
//    'rect'   has nested structs (corners). Click the triangles to hide/show.
//    'shape'  has a union and an enum tag.
//    'cfg'    has bitfields and a char array.
//    'people' is an array of structs.
//    'grid'   is a 2D array.
//    'zeros'  shows repeated elements as one row: [1..98] = 0 <98x>.
//
//    Try RMB -> 'Hide all details' and 'Show all details'.
//    Try RMB on a member -> 'Display rect.topLeft' for a separate display.
// ---------------------------------------------------------------

struct Point {
    int x;
    int y;
};

struct Rect {
    Point topLeft;
    Point bottomRight;
    char  label[12];
};

enum ShapeKind { CIRCLE, SQUARE };

struct Shape {
    ShapeKind kind;
    union {
        struct { double radius; }        circle;
        struct { double side; int fill; } square;
    } u;
};

struct Config {
    unsigned int verbose : 1;
    unsigned int level   : 3;
    unsigned int mode    : 4;
    char         name[10];
    double       scale;
};

struct Person {
    char name[12];
    int  age;
};

void section_structs () {

    Rect   rect   = { {10, 20}, {110, 220}, "window" };
    Shape  shape  = { CIRCLE, {} };
    Config cfg    = { 1, 5, 9, "fast", 1.5 };
    Person people[3] = { {"Ann", 31}, {"Bob", 42}, {"Cy", 7} };
    int    grid[3][4];
    int    zeros[100] = {0};

    shape.u.circle.radius = 2.5;

    for (int r=0; r<3; r++) {
        for (int c=0; c<4; c++) {
            grid[r][c] = r * 10 + c;
        }
    }

    zeros[0]  = 1;
    zeros[99] = 2;

    stop("structs");                                            // STOP 3

    // Move the rectangle and age everyone. Changed rows are highlighted.
    rect.topLeft.x     += 5;
    rect.bottomRight.y += 5;

    for (auto& p : people) {
        p.age++;
    }

    shape.kind          = SQUARE;
    shape.u.square.side = 4.0;
    shape.u.square.fill = 1;

    stop("structs changed");                                    // STOP 4

    (void)rect; (void)shape; (void)cfg; (void)people; (void)grid; (void)zeros;
}

// ---------------------------------------------------------------
// 3. Linked list
//
//    Display: head
//
//    Double-click 'head' to display '*head', then its 'next', and so on.
//    The last node's 'next' is 0x0 and can't be followed.
//
//    Check 'Auto' and continue. The list is reversed one node per stop.
//    'prev', 'cur', and 'next' walk the list. Display them too, and
//    double-click them. Their arrows go to the existing node displays
//    (same address) instead of making copies. At each stop, those
//    arrows move to the node the pointer now points to, or are removed
//    if that node isn't displayed.
//
//    At STOP 5, RMB -> 'Disable' the '*head' display. It shows just
//    '(disabled)' and isn't refreshed. Continue to STOP 6 and RMB ->
//    'Enable' it. Its 'next' is now 0x0, highlighted as changed.
//
//    RMB on the background -> 'Display local variables' shows a 'Locals'
//    display with head, prev, cur (and the loop's 'next' from STOP 6).
//    Its pointers can be followed too. 'Display arguments' shows 'Args'.
// ---------------------------------------------------------------

struct Node {
    int   value;
    Node* next;
};

Node* push (Node* head, int value) {

    Node* n = new Node;
    n->value = value;
    n->next  = head;

    return n;
}

Node* section_linkedlist () {

    Node* head = nullptr;

    for (int v=50; v>=10; v-=10) {
        head = push(head, v);
    }

    stop("list built");                                         // STOP 5

    // Reverse it, one node per stop.
    Node* prev = nullptr;
    Node* cur  = head;

    while (cur) {
        Node* next = cur->next;
        cur->next  = prev;
        prev       = cur;
        cur        = next;

        stop("list reversing");                                 // STOP 6
    }

    head = prev;

    stop("list reversed");                                      // STOP 7

    return head;
}

// ---------------------------------------------------------------
// 4. Circular, doubly linked list
//
//    Display: ring
//
//    Follow 'next' around the ring. The fourth node's 'next' points back
//    to the first display, so the arrow closes the circle. 'prev' arrows
//    point back to displays that already exist.
// ---------------------------------------------------------------

struct DNode {
    DNode*      prev;
    const char* name;
    DNode*      next;
};

DNode* section_ring () {

    static const char* names[] = { "north", "east", "south", "west" };

    DNode* nodes[4];

    for (int i=0; i<4; i++) {
        nodes[i] = new DNode{ nullptr, names[i], nullptr };
    }

    for (int i=0; i<4; i++) {
        nodes[i]->next = nodes[(i+1) % 4];
        nodes[i]->prev = nodes[(i+3) % 4];
    }

    DNode* ring = nodes[0];

    stop("ring");                                               // STOP 8

    // Rotate. 'ring' now points at "east". After a refresh, the '*ring'
    // display shows the new node.
    ring = ring->next;

    stop("ring rotated");                                       // STOP 9

    return ring;
}

// ---------------------------------------------------------------
// 5. Binary search tree
//
//    Display: root
//
//    Follow 'left' and 'right'. Then press 'Layout' to arrange the
//    displays as a tree. Drag displays around; the arrows follow.
// ---------------------------------------------------------------

struct Tree {
    int   key;
    Tree* left;
    Tree* right;
};

Tree* insert (Tree* t, int key) {

    if (t == nullptr) {
        return new Tree{ key, nullptr, nullptr };
    }

    if (key < t->key) {
        t->left = insert(t->left, key);
    }else{
        t->right = insert(t->right, key);
    }

    return t;
}

Tree* section_tree () {

    Tree* root = nullptr;
    int   keys[] = { 50, 30, 70, 20, 40, 60, 80, 35, 65 };

    for (int k : keys) {
        root = insert(root, k);
    }

    stop("tree");                                               // STOP 10

    return root;
}

// ---------------------------------------------------------------
// 6. Pointers
//
//    Display: pp, self, mid, vp, fp, nothing, table, holder
//
//    'pp'      int**. Double-click twice: pp -> *pp -> **pp.
//    'self'    A struct whose 'me' points to itself. Drawn as a loop.
//    'mid'     Points into the middle of 'numbers'. '*mid' is numbers[2].
//    'vp'      void*. Following it gives gdb's error "Attempt to
//              dereference a generic pointer." in the new display.
//    'fp'      A function pointer. Shown as a value, not a link.
//    'nothing' A null pointer. Not a link.
//    'table'   An array of pointers. Each element can be followed.
//    'holder'  A struct holding pointers to other locals.
// ---------------------------------------------------------------

struct Self {
    int   id;
    Self* me;
};

struct Holder {
    int*   count;
    Point* where;
    Self*  self;
};

int square (int x) {
    return x * x;
}

void section_pointers () {

    int     value   = 99;
    int*    p       = &value;
    int**   pp      = &p;
    Self    self    = { 1, nullptr };
    int     numbers[5] = { 10, 20, 30, 40, 50 };
    int*    mid     = &numbers[2];
    void*   vp      = &value;
    int   (*fp)(int) = square;
    Point*  nothing = nullptr;
    Point   a       = { 1, 2 };
    Point   b       = { 3, 4 };
    Point*  table[3] = { &a, nullptr, &b };
    Holder  holder  = { &value, &a, &self };

    self.me = &self;

    stop("pointers");                                           // STOP 11

    // Move things. 'mid' moves along the array, '*pp' now points at numbers[4].
    mid++;
    p = &numbers[4];
    table[1] = &a;
    value = fp(5);

    stop("pointers changed");                                   // STOP 12

    (void)pp; (void)mid; (void)vp; (void)table; (void)nothing; (void)holder;
}

// ---------------------------------------------------------------
// 7. C++
//
//    Display: circle, base, ref, text, numbers, ages, owned, shapes
//
//    'circle'  A derived class. '<Shape2D>' is its base class part, and
//              '_vptr.Shape2D' is the virtual table pointer.
//    'base'    A Shape2D* that points at the circle. Double-click it.
//              '*base' shows only the Shape2D part unless you first run
//              'set print object on' in the gdb console.
//    'ref'     A reference to 'circle'. gdb prints it as '@0x...', so it's
//              shown as a value, not a link. Display 'ref' to see the object.
//    'text'    std::string. Needs gdb's pretty printers.
//    'numbers' std::vector<int>. "std::vector of length 5, capacity 5 = {...}".
//    'ages'    std::map<std::string,int>. Keys show as ["name"].
//    'owned'   std::unique_ptr<Point>. Its 'get()' row can be followed.
//    'shapes'  std::vector<Shape2D*>. Each element can be followed.
// ---------------------------------------------------------------

class Shape2D {
    public:
        Shape2D (const char* n) : name(n) {}
        virtual ~Shape2D () {}
        virtual double area () const = 0;

        const char* name;
};

class Circle2D : public Shape2D {
    public:
        Circle2D (double r) : Shape2D("circle"), radius(r) {}
        double area () const override { return 3.14159 * radius * radius; }

        double radius;
};

class Square2D : public Shape2D {
    public:
        Square2D (double s) : Shape2D("square"), side(s) {}
        double area () const override { return side * side; }

        double side;
};

void section_cplusplus () {

    Circle2D                    circle(2.0);
    Square2D                    square(3.0);
    Shape2D*                    base    = &circle;
    Circle2D&                   ref     = circle;
    std::string                 text    = "Hello, std::string";
    std::vector<int>            numbers = { 1, 1, 2, 3, 5 };
    std::map<std::string,int>   ages    = { {"Ann", 31}, {"Bob", 42} };
    std::unique_ptr<Point>      owned(new Point{ 7, 8 });
    std::vector<Shape2D*>       shapes  = { &circle, &square };

    stop("c++");                                                // STOP 13

    numbers.push_back(8);
    ages["Cy"] = 7;
    ref.radius = 4.0;
    text += "!";

    stop("c++ changed");                                        // STOP 14

    (void)base;
}

// ---------------------------------------------------------------
// 8. Scope
//
//    Display: counter (at STOP 15)
//
//    'counter' is local to section_scope(). When main() calls the next
//    section, it's out of scope and its display is hidden (as in DDD).
//    It's shown again at STOP 17, when section_scope() runs again, with
//    'counter' = 200 highlighted as changed.
//    Also display a name that doesn't exist, like 'nosuch'. A display
//    that was never valid isn't hidden. It shows gdb's error.
// ---------------------------------------------------------------

void section_scope (int round) {

    int counter = round * 100;

    if (round == 1) {
        stop("scope 1");                                        // STOP 15
    }else{
        stop("scope 2");                                        // STOP 17
    }

    (void)counter;
}

// ---------------------------------------------------------------
// 9. Aliases
//
//    Display: box, inner
//
//    'box' and its first member 'box.first' have the same address. So do
//    '*inner' and 'box'. Double-click 'inner': the arrow goes to the 'box'
//    display (same address and type).
//
//    Display 'box.first' too, before 'box'. It has the same address as
//    'box', but its type is Point, not Box, so the arrow still goes to
//    'box'. Types are compared as gdb names them, so a typedef name and
//    the struct name it stands for don't match.
// ---------------------------------------------------------------

struct Box {
    Point first;
    Point second;
};

void section_aliases () {

    Box    box   = { {1, 2}, {3, 4} };
    Box*   inner = &box;

    stop("aliases");                                            // STOP 16

    (void)inner;
}

// ---------------------------------------------------------------
// 10. Block scope
//
//    Display: inner, outer, &inner (at STOP 18)
//
//    'inner' is local to a block inside a loop. Each pass enters the
//    block (STOP 18) and leaves it (STOP 19).
//
//    STOP 18  pass 1  'inner' = 10. Display 'inner', 'outer', and
//                     '&inner'. Double-click '&inner'. The arrow goes
//                     to the 'inner' display (same address and type).
//    STOP 19  pass 1  Out of the block. The 'inner' and '&inner'
//                     displays, and the arrow, are hidden.
//    STOP 18  pass 2  Back in scope. They're shown again, in the same
//                     place. 'inner' = 20 is highlighted as changed.
//    STOP 19  pass 2  Hidden again.
//    STOP 20          A different 'outer' shadows the first one. The
//                     'outer' display isn't hidden. It shows the inner
//                     'outer' = 99, highlighted as changed.
// ---------------------------------------------------------------

void section_blocks () {

    int outer = 1;

    for (int pass=1; pass<=2; pass++) {

        {
            int inner = pass * 10;

            stop("block in");                                   // STOP 18

            (void)inner;
        }

        stop("block out");                                      // STOP 19
    }

    {
        int outer = 99;

        stop("shadowed");                                       // STOP 20

        (void)outer;
    }

    (void)outer;
}

// ---------------------------------------------------------------
// 11. Same name
//
//    Display: value, calls (at STOP 21)
//
//    first() and second() each have a local named 'value'. 'calls' is a
//    global. first() runs, then second(), then first() again.
//
//    STOP 21  first()   Display 'value' (10) and 'calls'. In the
//                       'Displays' dialog, 'value' has scope 'first'.
//                       'calls' has no scope. It's a global.
//    STOP 22  second()  The 'value' display is hidden. It's first()'s
//                       'value', not second()'s. 'calls' is still shown.
//                       Display 'value' again. It's a new display, with
//                       scope 'second' (20).
//    STOP 21  first()   first()'s 'value' display is back (11, changed).
//                       second()'s is hidden.
// ---------------------------------------------------------------

int calls = 0;

void first (int base) {

    int value = base;

    calls++;

    stop("same name, first");                                   // STOP 21

    (void)value;
}

void second (int base) {

    int value = base;

    calls++;

    stop("same name, second");                                  // STOP 22

    (void)value;
}

void section_samename () {

    first(10);
    second(20);
    first(11);
}

int main () {

    section_scalars();
    section_structs();

    Node*  list = section_linkedlist();
    DNode* ring = section_ring();
    Tree*  tree = section_tree();

    section_pointers();
    section_cplusplus();
    section_scope(1);
    section_aliases();
    section_scope(2);
    section_blocks();
    section_samename();

    printf("list %d, ring %s, tree %d\n", list->value, ring->name, tree->key);

    return 0;
}
