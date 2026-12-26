# Stage 1 audit

Stage 1 review of all tracked Lisp, ERT tests, 22 SEML files, JS, CSS, SVG, build and hook files, workflow and lockfile. Findings await independent verification.

## 12 findings

### S01 Test coverage

tests/leaf-browser-test.el:184-197

The literal filter test passes with regexp-quote replaced by identity in the filter. Red.Apple matches both patterns. Add RedXApple as an excluded control for red.

### S02 Dead templates

seml/home.seml:18-26

The import graph reaches 17 of 22 templates. No path reaches .component.seml, .custom-variables-debug.seml, .header-editor.seml, .main-finder.seml or .slideout.seml. Check external template users before removal.

### S03 Duplicate markup

seml/.component.seml:27-73

The inactive file, directory, completion and most free-form branches emit identical textarea markup. The float arm at line 19 spells its selector flaot.

### S04 Duplicate logic

seml/.main-finder.seml:10-13 and seml/.slideout.seml:8-12

Both inactive file pickers expand the same three wildcard patterns over a target directory.

### S05 Dead branch

seml/.head.seml:11

home.seml returns the AJAX paragraph before importing the head. The ajaxp title cannot render.

### S06 Duplicate guard

seml/.footer.seml:4-8

The debug import repeats its enclosing debugp condition without an intervening assignment.

### S07 Duplicate guard

seml/.sidenav-group.seml:6-9

Adjacent homep checks guard merging and filtering. Keep their order if combined.

### S08 Duplicate routing

leaf-browser.el:253-264

Every accepted non-status page request calls leaf-browser--page twice. The first result only tests for status. Preserve the second lookup under the forms binding for declaration-only groups.

### S09 Unused bindings

leaf-browser.el:151-152

No bundled template reads httpd-request or httpd-split-path. Check custom root directories before changing the render context.

### S10 Broken link

leaf-browser.el:110-112,199-208 and seml/.sidenav-group.seml:7-16

The reader accepts (leaf nil) because nil is a symbol. The sidebar links to /leaf-browser/group/nil but routing rejects a nil group even with that declaration bound. Align inclusion and lookup.

### S11 Display bug

seml/.main-info.seml:31

The simple-types container uses sction. It misses the padding from the .section rule in sources/main.css.

### S12 Link target

seml/.main-info.seml:23

The manual link uses _brank, a named target instead of the standard _blank keyword. Repeated clicks can reuse a browsing context.

## Test and cleanup decisions

All 13 tests have falsifiable assertions. S01 concerns a single missing negative control. No test purge is justified.

No redundant wrapper or code-restating comment identified. The HTTP and escaping helpers encode shared behavior. Compatibility aliases and legacy dependency handling serve supported versions.

No fixed sleeps or victim delays identified. The process waits handle events with time limits. See ci-wins.md for the measured polling cost.
