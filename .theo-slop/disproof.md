# Independent disproof

Stage 1 at 9a9a6a4bc83edaad8814352a55ada227cb855a1b

6 survived / 2 vetoed / 4 disproved

Counts cover S01 through S12 only. Separate leads are assessed below. A disproved recommendation lacks an actionable benefit even where the observation is accurate. A veto blocks a change for compatibility or correctness.

Debian 13, Emacs 30.1 -Q --batch, source load and baseline.json dependency SHAs. Unmodified ERT passed 13/13. Only this runtime was tested. Preserve all api-surface.before.txt entries including legacy aliases, options, query state, session commands, servlet aliases, GET and HEAD behavior, assets and routes. No source, tests, workflow or lockfile changed.

## Audit findings

### S01 (survived)

tests/leaf-browser-test.el:184-197

The literal search test passed with regexp-quote dynamically replaced by identity inside the filter. With RedXApple added, red. returns only Red.Apple normally and both names under mutation. Add that excluded control and retain the HTTP assertions.

### S02 (vetoed)

seml/home.seml:18-26

Following all literal seml-import calls from home.seml reached 17 of 22 files. No tracked caller references .component, .custom-variables-debug, .header-editor, .main-finder or .slideout (all .seml). These are dormant locally. The configurable template root permits downstream compositions and no external usage inventory establishes deletion safety. Keep the files.

### S03 (disproved)

seml/.component.seml:27-73

The repeated textareas and flaot spelling are present, but no bundled page imports .component.seml. The character input and fallback caption also differ. Reworking this dormant picker has no demonstrated benefit and changing float dispatch alters external output.

### S04 (disproved)

seml/.main-finder.seml:10-13 and seml/.slideout.seml:8-12

The glob lists match, but the finder takes targetpath and encodes full links while the slideout derives a directory from targetfile and displays basenames. Neither has a live importer. Extracting shared code adds maintenance without a working caller.

### S05 (survived)

seml/.head.seml:11

home.seml:18-21 selects a paragraph before the only .head.seml import. GET /leaf-browser/ajax returned the message without a head. The status servlet bypasses rendering entirely. Only the ajaxp title arm is dead in the bundled flow. Keep both endpoints and the home.seml predicate.

### S06 (survived)

seml/.footer.seml:4-8

The outer debugp already gates the entire row. Only literal markup separates it from the identical inner guard. Keep the outer check and splice the import there at its current position. With debug enabled, home showed Debug Information and ?release=yes suppressed it.

### S07 (disproved)

seml/.sidenav-group.seml:6-9

The homep checks protect separate operations. Merging declarations before filtering is meaningful, especially for declaration-only matches. Combining the guards changes no result and has no measured value. Leave group pages unfiltered.

### S08 (disproved)

leaf-browser.el:253-264

Tracing --page confirmed two home lookups but a declaration-only novice-28898 returned nil first and (group novice-28898) after forms were bound, yielding HTTP 200. Reusing the first result breaks this case. Status with a trailing slash took one lookup. No measured gain justifies restructuring dispatch.

### S09 (vetoed)

leaf-browser.el:151-152

Bundled debug output reads path and query only. Pinned simple-httpd.el:623-633 declares httpd-request and httpd-split-path special, making both visible during SEML evaluation. A custom home.seml selected by leaf-browser-root-dir or lbrowser-root-dir can read them. Preserve both and the servlet signatures.

### S10 (survived)

leaf-browser.el:110-112,199-208 and seml/.sidenav-group.seml:7-16

With (leaf nil) and (leaf novice-28898) in a temporary configuration, home emitted /leaf-browser/group/nil and following it returned 404. The control returned 200. The sidebar removes nil before appending declaration names, and the route requires a truthy group. Skip nil when building sidebar links. Preserve parsed forms and unknown-group rejection.

### S11 (survived)

seml/.main-info.seml:31

GET /leaf-browser/info emitted sction scrollspy. sources/main.css:105 applies padding-block of .75rem to .section only. Nested sections cannot supply that padding to the parent. Correct the class while retaining the simple-types id and scrollspy.

### S12 (survived)

seml/.main-info.seml:23

The info response contains target="_brank". This is an invalid reserved-prefix name and lacks _blank semantics. Both .github-corner.seml and .sidenav.seml use _blank with noopener noreferrer. Match that convention and keep the manual URL. Actual tab reuse depends on browser behavior.

## Separate performance and workflow leads

### ci-wins.md (survived)

At tests/leaf-browser-test.el:82 the wait pumps network events. No victim child sleeps exist. In fresh processes I evaluated the same request defun in memory with only 0.05 (A) or 0.005 (B) changed. ABBAABBAAB wall seconds including startup were A [1.813, 1.880, 1.838, 1.840, 1.883] and B [0.442, 0.491, 0.512, 0.533, 0.519]. All ten passed 13/13. Median 1.840 / 0.512 = 3.59x. Retain the five-second deadline, liveness assertion and both lifecycle waits. Slow requests can poll more often. Verify the version matrix before adoption.

### 10wh.md (vetoed)

Rerunning the supplied 5000-form benchmark gave 16.80x geometric mean over ten warm pairs with equality checks. This verifies the narrow timing claim. The prototype reads twice on a miss, so a file change between reads can associate the wrong forms with the saved text. Shared mutable results, multiple files and cleanup on close are untested. No production cache or whole-request gain is approved.

### workflow (disproved)

Six distinct Emacs jobs each call make check once with shared .keg prerequisites and legacy HTTP pins for two versions. No duplicate job or measured cache, cancellation or job-timeout gain. Keep the workflow and actions.lock unchanged.
