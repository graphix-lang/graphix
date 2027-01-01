// Populate the sidebar
//
// This is a script, and not included directly in the page, to control the total size of the book.
// The TOC contains an entry for each page, so if each page includes a copy of the TOC,
// the total size of the page becomes O(n**2).
class MDBookSidebarScrollbox extends HTMLElement {
    constructor() {
        super();
    }
    connectedCallback() {
        this.innerHTML = '<ol class="chapter"><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="intro.html"><strong aria-hidden="true">1.</strong> Intro to Graphix</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="install.html"><strong aria-hidden="true">2.</strong> Installing Graphix</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="editor.html"><strong aria-hidden="true">3.</strong> Editor Setup</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="getting_started.html"><strong aria-hidden="true">4.</strong> Getting Started</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="core/overview.html"><strong aria-hidden="true">5.</strong> Core Language</a></span><ol class="section"><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="core/fundamental_types.html"><strong aria-hidden="true">5.1.</strong> Fundamental Types</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="core/reading_types.html"><strong aria-hidden="true">5.2.</strong> Reading Type Signatures</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="core/let_binds.html"><strong aria-hidden="true">5.3.</strong> Let Binds</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="core/connect.html"><strong aria-hidden="true">5.4.</strong> Connect</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="core/block.html"><strong aria-hidden="true">5.5.</strong> Blocks</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="core/use.html"><strong aria-hidden="true">5.6.</strong> Use</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="core/select.html"><strong aria-hidden="true">5.7.</strong> Select</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="core/seq.html"><strong aria-hidden="true">5.8.</strong> Seq and Seqq</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="core/on.html"><strong aria-hidden="true">5.9.</strong> On Blocks</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="core/fresh.html"><strong aria-hidden="true">5.10.</strong> Fresh Blocks</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="core/error.html"><strong aria-hidden="true">5.11.</strong> Error Handling</a></span></li></ol><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="functions/overview.html"><strong aria-hidden="true">6.</strong> Functions</a></span><ol class="section"><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="functions/labeled.html"><strong aria-hidden="true">6.1.</strong> Labeled and Optional Arguments</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="functions/closures.html"><strong aria-hidden="true">6.2.</strong> Closures</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="functions/first_class.html"><strong aria-hidden="true">6.3.</strong> First Class Functions</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="functions/late_binding.html"><strong aria-hidden="true">6.4.</strong> Late Binding</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="functions/polymorphism.html"><strong aria-hidden="true">6.5.</strong> Polymorphism</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="functions/recursion.html"><strong aria-hidden="true">6.6.</strong> Recursion</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="functions/semantics.html"><strong aria-hidden="true">6.7.</strong> Detailed Semantics</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="functions/parallel.html"><strong aria-hidden="true">6.8.</strong> Parallel Evaluation</a></span></li></ol><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="udt/overview.html"><strong aria-hidden="true">7.</strong> User Defined Types</a></span><ol class="section"><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="udt/structs.html"><strong aria-hidden="true">7.1.</strong> Structs</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="udt/variants.html"><strong aria-hidden="true">7.2.</strong> Variants</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="udt/tuples.html"><strong aria-hidden="true">7.3.</strong> Tuples</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="udt/named.html"><strong aria-hidden="true">7.4.</strong> Named Types</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="udt/polymorphic.html"><strong aria-hidden="true">7.5.</strong> Parametric Polymorphism</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="udt/recursive.html"><strong aria-hidden="true">7.6.</strong> Recursive Types</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="udt/references.html"><strong aria-hidden="true">7.7.</strong> References</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="udt/traits.html"><strong aria-hidden="true">7.8.</strong> Traits</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="udt/collection.html"><strong aria-hidden="true">7.9.</strong> Implementing Collection</a></span></li></ol><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="modules/overview.html"><strong aria-hidden="true">8.</strong> Modules</a></span><ol class="section"><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="modules/implementation.html"><strong aria-hidden="true">8.1.</strong> Implementation Files</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="modules/interfaces.html"><strong aria-hidden="true">8.2.</strong> Interface Files</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="modules/dynamic.html"><strong aria-hidden="true">8.3.</strong> Dynamic Modules</a></span></li></ol><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="shell.html"><strong aria-hidden="true">9.</strong> The Graphix Shell</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="debugger.html"><strong aria-hidden="true">10.</strong> Debugging a Running Program</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/overview.html"><strong aria-hidden="true">11.</strong> The Standard Library</a></span><ol class="section"><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/core.html"><strong aria-hidden="true">11.1.</strong> core</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/array.html"><strong aria-hidden="true">11.2.</strong> array</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/map.html"><strong aria-hidden="true">11.3.</strong> map</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/str.html"><strong aria-hidden="true">11.4.</strong> str</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/re.html"><strong aria-hidden="true">11.5.</strong> re</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/rand.html"><strong aria-hidden="true">11.6.</strong> rand</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/sys.html"><strong aria-hidden="true">11.7.</strong> sys</a></span><ol class="section"><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/sys/io.html"><strong aria-hidden="true">11.7.1.</strong> io</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/sys/fs.html"><strong aria-hidden="true">11.7.2.</strong> fs</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/sys/process.html"><strong aria-hidden="true">11.7.3.</strong> process</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/sys/tcp.html"><strong aria-hidden="true">11.7.4.</strong> tcp</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/sys/tls.html"><strong aria-hidden="true">11.7.5.</strong> tls</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/sys/net.html"><strong aria-hidden="true">11.7.6.</strong> net</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/sys/time.html"><strong aria-hidden="true">11.7.7.</strong> time</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/sys/dirs.html"><strong aria-hidden="true">11.7.8.</strong> dirs</a></span></li></ol><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/http.html"><strong aria-hidden="true">11.8.</strong> http</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/json.html"><strong aria-hidden="true">11.9.</strong> json</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/toml.html"><strong aria-hidden="true">11.10.</strong> toml</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/pack.html"><strong aria-hidden="true">11.11.</strong> pack</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/xls.html"><strong aria-hidden="true">11.12.</strong> xls</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/sqlite.html"><strong aria-hidden="true">11.13.</strong> sqlite</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/db.html"><strong aria-hidden="true">11.14.</strong> db</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/list.html"><strong aria-hidden="true">11.15.</strong> list</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/args.html"><strong aria-hidden="true">11.16.</strong> args</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/hbs.html"><strong aria-hidden="true">11.17.</strong> hbs</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="stdlib/audio.html"><strong aria-hidden="true">11.18.</strong> audio</a></span></li></ol><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/overview.html"><strong aria-hidden="true">12.</strong> Building UIs With Graphix</a></span><ol class="section"><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/overview.html"><strong aria-hidden="true">12.1.</strong> TUIs</a></span><ol class="section"><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/style.html"><strong aria-hidden="true">12.1.1.</strong> style</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/barchart.html"><strong aria-hidden="true">12.1.2.</strong> barchart</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/block.html"><strong aria-hidden="true">12.1.3.</strong> block</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/browser.html"><strong aria-hidden="true">12.1.4.</strong> browser</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/calendar.html"><strong aria-hidden="true">12.1.5.</strong> calendar</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/canvas.html"><strong aria-hidden="true">12.1.6.</strong> canvas</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/chart.html"><strong aria-hidden="true">12.1.7.</strong> chart</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/text.html"><strong aria-hidden="true">12.1.8.</strong> text</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/paragraph.html"><strong aria-hidden="true">12.1.9.</strong> paragraph</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/gauge.html"><strong aria-hidden="true">12.1.10.</strong> gauge</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/linegauge.html"><strong aria-hidden="true">12.1.11.</strong> linegauge</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/input.html"><strong aria-hidden="true">12.1.12.</strong> input</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/line_edit.html"><strong aria-hidden="true">12.1.13.</strong> line_edit</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/form.html"><strong aria-hidden="true">12.1.14.</strong> form</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/layout.html"><strong aria-hidden="true">12.1.15.</strong> layout</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/list.html"><strong aria-hidden="true">12.1.16.</strong> list</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/overlay.html"><strong aria-hidden="true">12.1.17.</strong> overlay</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/scroll.html"><strong aria-hidden="true">12.1.18.</strong> scroll</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/sparkline.html"><strong aria-hidden="true">12.1.19.</strong> sparkline</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/table.html"><strong aria-hidden="true">12.1.20.</strong> table</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/tui/tabs.html"><strong aria-hidden="true">12.1.21.</strong> tabs</a></span></li></ol><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/overview.html"><strong aria-hidden="true">12.2.</strong> GUIs</a></span><ol class="section"><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/types.html"><strong aria-hidden="true">12.2.1.</strong> Types</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/theming.html"><strong aria-hidden="true">12.2.2.</strong> Theming</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/text.html"><strong aria-hidden="true">12.2.3.</strong> Text</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/button.html"><strong aria-hidden="true">12.2.4.</strong> Button</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/text_input.html"><strong aria-hidden="true">12.2.5.</strong> Text Input</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/text_editor.html"><strong aria-hidden="true">12.2.6.</strong> Text Editor</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/checkbox.html"><strong aria-hidden="true">12.2.7.</strong> Checkbox</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/toggler.html"><strong aria-hidden="true">12.2.8.</strong> Toggler</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/radio.html"><strong aria-hidden="true">12.2.9.</strong> Radio</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/slider.html"><strong aria-hidden="true">12.2.10.</strong> Sliders &amp; Progress Bar</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/pick_list.html"><strong aria-hidden="true">12.2.11.</strong> Pick List</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/combo_box.html"><strong aria-hidden="true">12.2.12.</strong> Combo Box</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/column.html"><strong aria-hidden="true">12.2.13.</strong> Column</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/row.html"><strong aria-hidden="true">12.2.14.</strong> Row</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/container.html"><strong aria-hidden="true">12.2.15.</strong> Container</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/scrollable.html"><strong aria-hidden="true">12.2.16.</strong> Scrollable</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/stack.html"><strong aria-hidden="true">12.2.17.</strong> Stack</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/space.html"><strong aria-hidden="true">12.2.18.</strong> Space &amp; Rules</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/canvas.html"><strong aria-hidden="true">12.2.19.</strong> Canvas</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/chart.html"><strong aria-hidden="true">12.2.20.</strong> Chart</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/image.html"><strong aria-hidden="true">12.2.21.</strong> Image &amp; SVG</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/tooltip.html"><strong aria-hidden="true">12.2.22.</strong> Tooltip</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/mouse_area.html"><strong aria-hidden="true">12.2.23.</strong> Mouse Area</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/keyboard_area.html"><strong aria-hidden="true">12.2.24.</strong> Keyboard Area</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/clipboard.html"><strong aria-hidden="true">12.2.25.</strong> Clipboard</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/grid.html"><strong aria-hidden="true">12.2.26.</strong> Grid</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/qr_code.html"><strong aria-hidden="true">12.2.27.</strong> QR Code</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/markdown.html"><strong aria-hidden="true">12.2.28.</strong> Markdown</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/table.html"><strong aria-hidden="true">12.2.29.</strong> Table</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/data_table.html"><strong aria-hidden="true">12.2.30.</strong> Data Table</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="ui/gui/menu.html"><strong aria-hidden="true">12.2.31.</strong> Menus</a></span></li></ol></li></ol><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="packages/overview.html"><strong aria-hidden="true">13.</strong> Packages</a></span><ol class="section"><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="packages/using.html"><strong aria-hidden="true">13.1.</strong> Using Packages</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="packages/creating.html"><strong aria-hidden="true">13.2.</strong> Creating Packages</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="packages/standalone.html"><strong aria-hidden="true">13.3.</strong> Standalone Binaries</a></span></li></ol><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="embedding/overview.html"><strong aria-hidden="true">14.</strong> Embedding And Extending Graphix</a></span><ol class="section"><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="embedding/builtins.html"><strong aria-hidden="true">14.1.</strong> Writing Built in Functions</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="embedding/shell.html"><strong aria-hidden="true">14.2.</strong> Custom Embedded Applications</a></span></li><li class="chapter-item expanded "><span class="chapter-link-wrapper"><a href="embedding/rt.html"><strong aria-hidden="true">14.3.</strong> Using Graphix as Embedded Scripting</a></span></li></ol></li></ol>';
        // Set the current, active page, and reveal it if it's hidden
        let current_page = document.location.href.toString().split('#')[0].split('?')[0];
        if (current_page.endsWith('/')) {
            current_page += 'index.html';
        }
        const links = Array.prototype.slice.call(this.querySelectorAll('a'));
        const l = links.length;
        for (let i = 0; i < l; ++i) {
            const link = links[i];
            const href = link.getAttribute('href');
            if (href && !href.startsWith('#') && !/^(?:[a-z+]+:)?\/\//.test(href)) {
                link.href = path_to_root + href;
            }
            // The 'index' page is supposed to alias the first chapter in the book.
            // Check both with and without the '.html' suffix to be robust against pretty URLs
            if (link.href.replace(/\.html$/, '') === current_page.replace(/\.html$/, '')
                || i === 0
                && path_to_root === ''
                && current_page.endsWith('/index.html')) {
                link.classList.add('active');
                let parent = link.parentElement;
                while (parent) {
                    if (parent.tagName === 'LI' && parent.classList.contains('chapter-item')) {
                        parent.classList.add('expanded');
                    }
                    parent = parent.parentElement;
                }
            }
        }
        // Track and set sidebar scroll position
        this.addEventListener('click', e => {
            if (e.target.tagName === 'A') {
                const clientRect = e.target.getBoundingClientRect();
                const sidebarRect = this.getBoundingClientRect();
                sessionStorage.setItem('sidebar-scroll-offset', clientRect.top - sidebarRect.top);
            }
        }, { passive: true });
        const sidebarScrollOffset = sessionStorage.getItem('sidebar-scroll-offset');
        sessionStorage.removeItem('sidebar-scroll-offset');
        if (sidebarScrollOffset !== null) {
            // preserve sidebar scroll position when navigating via links within sidebar
            const activeSection = this.querySelector('.active');
            if (activeSection) {
                const clientRect = activeSection.getBoundingClientRect();
                const sidebarRect = this.getBoundingClientRect();
                const currentOffset = clientRect.top - sidebarRect.top;
                this.scrollTop += currentOffset - parseFloat(sidebarScrollOffset);
            }
        } else {
            // scroll sidebar to current active section when navigating via
            // 'next/previous chapter' buttons
            const activeSection = document.querySelector('#mdbook-sidebar .active');
            if (activeSection) {
                activeSection.scrollIntoView({ block: 'center' });
            }
        }
        // Toggle buttons
        const sidebarAnchorToggles = document.querySelectorAll('.chapter-fold-toggle');
        function toggleSection(ev) {
            ev.currentTarget.parentElement.parentElement.classList.toggle('expanded');
        }
        Array.from(sidebarAnchorToggles).forEach(el => {
            el.addEventListener('click', toggleSection);
        });
    }
}
window.customElements.define('mdbook-sidebar-scrollbox', MDBookSidebarScrollbox);


// ---------------------------------------------------------------------------
// Support for dynamically adding headers to the sidebar.

(function() {
    // This is used to detect which direction the page has scrolled since the
    // last scroll event.
    let lastKnownScrollPosition = 0;
    // This is the threshold in px from the top of the screen where it will
    // consider a header the "current" header when scrolling down.
    const defaultDownThreshold = 150;
    // Same as defaultDownThreshold, except when scrolling up.
    const defaultUpThreshold = 300;
    // The threshold is a virtual horizontal line on the screen where it
    // considers the "current" header to be above the line. The threshold is
    // modified dynamically to handle headers that are near the bottom of the
    // screen, and to slightly offset the behavior when scrolling up vs down.
    let threshold = defaultDownThreshold;
    // This is used to disable updates while scrolling. This is needed when
    // clicking the header in the sidebar, which triggers a scroll event. It
    // is somewhat finicky to detect when the scroll has finished, so this
    // uses a relatively dumb system of disabling scroll updates for a short
    // time after the click.
    let disableScroll = false;
    // Array of header elements on the page.
    let headers;
    // Array of li elements that are initially collapsed headers in the sidebar.
    // I'm not sure why eslint seems to have a false positive here.
    // eslint-disable-next-line prefer-const
    let headerToggles = [];
    // This is a debugging tool for the threshold which you can enable in the console.
    let thresholdDebug = false;

    // Updates the threshold based on the scroll position.
    function updateThreshold() {
        const scrollTop = window.pageYOffset || document.documentElement.scrollTop;
        const windowHeight = window.innerHeight;
        const documentHeight = document.documentElement.scrollHeight;

        // The number of pixels below the viewport, at most documentHeight.
        // This is used to push the threshold down to the bottom of the page
        // as the user scrolls towards the bottom.
        const pixelsBelow = Math.max(0, documentHeight - (scrollTop + windowHeight));
        // The number of pixels above the viewport, at least defaultDownThreshold.
        // Similar to pixelsBelow, this is used to push the threshold back towards
        // the top when reaching the top of the page.
        const pixelsAbove = Math.max(0, defaultDownThreshold - scrollTop);
        // How much the threshold should be offset once it gets close to the
        // bottom of the page.
        const bottomAdd = Math.max(0, windowHeight - pixelsBelow - defaultDownThreshold);
        let adjustedBottomAdd = bottomAdd;

        // Adjusts bottomAdd for a small document. The calculation above
        // assumes the document is at least twice the windowheight in size. If
        // it is less than that, then bottomAdd needs to be shrunk
        // proportional to the difference in size.
        if (documentHeight < windowHeight * 2) {
            const maxPixelsBelow = documentHeight - windowHeight;
            const t = 1 - pixelsBelow / Math.max(1, maxPixelsBelow);
            const clamp = Math.max(0, Math.min(1, t));
            adjustedBottomAdd *= clamp;
        }

        let scrollingDown = true;
        if (scrollTop < lastKnownScrollPosition) {
            scrollingDown = false;
        }

        if (scrollingDown) {
            // When scrolling down, move the threshold up towards the default
            // downwards threshold position. If near the bottom of the page,
            // adjustedBottomAdd will offset the threshold towards the bottom
            // of the page.
            const amountScrolledDown = scrollTop - lastKnownScrollPosition;
            const adjustedDefault = defaultDownThreshold + adjustedBottomAdd;
            threshold = Math.max(adjustedDefault, threshold - amountScrolledDown);
        } else {
            // When scrolling up, move the threshold down towards the default
            // upwards threshold position. If near the bottom of the page,
            // quickly transition the threshold back up where it normally
            // belongs.
            const amountScrolledUp = lastKnownScrollPosition - scrollTop;
            const adjustedDefault = defaultUpThreshold - pixelsAbove
                + Math.max(0, adjustedBottomAdd - defaultDownThreshold);
            threshold = Math.min(adjustedDefault, threshold + amountScrolledUp);
        }

        if (documentHeight <= windowHeight) {
            threshold = 0;
        }

        if (thresholdDebug) {
            const id = 'mdbook-threshold-debug-data';
            let data = document.getElementById(id);
            if (data === null) {
                data = document.createElement('div');
                data.id = id;
                data.style.cssText = `
                    position: fixed;
                    top: 50px;
                    right: 10px;
                    background-color: 0xeeeeee;
                    z-index: 9999;
                    pointer-events: none;
                `;
                document.body.appendChild(data);
            }
            data.innerHTML = `
                <table>
                  <tr><td>documentHeight</td><td>${documentHeight.toFixed(1)}</td></tr>
                  <tr><td>windowHeight</td><td>${windowHeight.toFixed(1)}</td></tr>
                  <tr><td>scrollTop</td><td>${scrollTop.toFixed(1)}</td></tr>
                  <tr><td>pixelsAbove</td><td>${pixelsAbove.toFixed(1)}</td></tr>
                  <tr><td>pixelsBelow</td><td>${pixelsBelow.toFixed(1)}</td></tr>
                  <tr><td>bottomAdd</td><td>${bottomAdd.toFixed(1)}</td></tr>
                  <tr><td>adjustedBottomAdd</td><td>${adjustedBottomAdd.toFixed(1)}</td></tr>
                  <tr><td>scrollingDown</td><td>${scrollingDown}</td></tr>
                  <tr><td>threshold</td><td>${threshold.toFixed(1)}</td></tr>
                </table>
            `;
            drawDebugLine();
        }

        lastKnownScrollPosition = scrollTop;
    }

    function drawDebugLine() {
        if (!document.body) {
            return;
        }
        const id = 'mdbook-threshold-debug-line';
        const existingLine = document.getElementById(id);
        if (existingLine) {
            existingLine.remove();
        }
        const line = document.createElement('div');
        line.id = id;
        line.style.cssText = `
            position: fixed;
            top: ${threshold}px;
            left: 0;
            width: 100vw;
            height: 2px;
            background-color: red;
            z-index: 9999;
            pointer-events: none;
        `;
        document.body.appendChild(line);
    }

    function mdbookEnableThresholdDebug() {
        thresholdDebug = true;
        updateThreshold();
        drawDebugLine();
    }

    window.mdbookEnableThresholdDebug = mdbookEnableThresholdDebug;

    // Updates which headers in the sidebar should be expanded. If the current
    // header is inside a collapsed group, then it, and all its parents should
    // be expanded.
    function updateHeaderExpanded(currentA) {
        // Add expanded to all header-item li ancestors.
        let current = currentA.parentElement;
        while (current) {
            if (current.tagName === 'LI' && current.classList.contains('header-item')) {
                current.classList.add('expanded');
            }
            current = current.parentElement;
        }
    }

    // Updates which header is marked as the "current" header in the sidebar.
    // This is done with a virtual Y threshold, where headers at or below
    // that line will be considered the current one.
    function updateCurrentHeader() {
        if (!headers || !headers.length) {
            return;
        }

        // Reset the classes, which will be rebuilt below.
        const els = document.getElementsByClassName('current-header');
        for (const el of els) {
            el.classList.remove('current-header');
        }
        for (const toggle of headerToggles) {
            toggle.classList.remove('expanded');
        }

        // Find the last header that is above the threshold.
        let lastHeader = null;
        for (const header of headers) {
            const rect = header.getBoundingClientRect();
            if (rect.top <= threshold) {
                lastHeader = header;
            } else {
                break;
            }
        }
        if (lastHeader === null) {
            lastHeader = headers[0];
            const rect = lastHeader.getBoundingClientRect();
            const windowHeight = window.innerHeight;
            if (rect.top >= windowHeight) {
                return;
            }
        }

        // Get the anchor in the summary.
        const href = '#' + lastHeader.id;
        const a = [...document.querySelectorAll('.header-in-summary')]
            .find(element => element.getAttribute('href') === href);
        if (!a) {
            return;
        }

        a.classList.add('current-header');

        updateHeaderExpanded(a);
    }

    // Updates which header is "current" based on the threshold line.
    function reloadCurrentHeader() {
        if (disableScroll) {
            return;
        }
        updateThreshold();
        updateCurrentHeader();
    }


    // When clicking on a header in the sidebar, this adjusts the threshold so
    // that it is located next to the header. This is so that header becomes
    // "current".
    function headerThresholdClick(event) {
        // See disableScroll description why this is done.
        disableScroll = true;
        setTimeout(() => {
            disableScroll = false;
        }, 100);
        // requestAnimationFrame is used to delay the update of the "current"
        // header until after the scroll is done, and the header is in the new
        // position.
        requestAnimationFrame(() => {
            requestAnimationFrame(() => {
                // Closest is needed because if it has child elements like <code>.
                const a = event.target.closest('a');
                const href = a.getAttribute('href');
                const targetId = href.substring(1);
                const targetElement = document.getElementById(targetId);
                if (targetElement) {
                    threshold = targetElement.getBoundingClientRect().bottom;
                    updateCurrentHeader();
                }
            });
        });
    }

    // Takes the nodes from the given head and copies them over to the
    // destination, along with some filtering.
    function filterHeader(source, dest) {
        const clone = source.cloneNode(true);
        clone.querySelectorAll('mark').forEach(mark => {
            mark.replaceWith(...mark.childNodes);
        });
        dest.append(...clone.childNodes);
    }

    // Scans page for headers and adds them to the sidebar.
    document.addEventListener('DOMContentLoaded', function() {
        const activeSection = document.querySelector('#mdbook-sidebar .active');
        if (activeSection === null) {
            return;
        }

        const main = document.getElementsByTagName('main')[0];
        headers = Array.from(main.querySelectorAll('h2, h3, h4, h5, h6'))
            .filter(h => h.id !== '' && h.children.length && h.children[0].tagName === 'A');

        if (headers.length === 0) {
            return;
        }

        // Build a tree of headers in the sidebar.

        const stack = [];

        const firstLevel = parseInt(headers[0].tagName.charAt(1));
        for (let i = 1; i < firstLevel; i++) {
            const ol = document.createElement('ol');
            ol.classList.add('section');
            if (stack.length > 0) {
                stack[stack.length - 1].ol.appendChild(ol);
            }
            stack.push({level: i + 1, ol: ol});
        }

        // The level where it will start folding deeply nested headers.
        const foldLevel = 3;

        for (let i = 0; i < headers.length; i++) {
            const header = headers[i];
            const level = parseInt(header.tagName.charAt(1));

            const currentLevel = stack[stack.length - 1].level;
            if (level > currentLevel) {
                // Begin nesting to this level.
                for (let nextLevel = currentLevel + 1; nextLevel <= level; nextLevel++) {
                    const ol = document.createElement('ol');
                    ol.classList.add('section');
                    const last = stack[stack.length - 1];
                    const lastChild = last.ol.lastChild;
                    // Handle the case where jumping more than one nesting
                    // level, which doesn't have a list item to place this new
                    // list inside of.
                    if (lastChild) {
                        lastChild.appendChild(ol);
                    } else {
                        last.ol.appendChild(ol);
                    }
                    stack.push({level: nextLevel, ol: ol});
                }
            } else if (level < currentLevel) {
                while (stack.length > 1 && stack[stack.length - 1].level > level) {
                    stack.pop();
                }
            }

            const li = document.createElement('li');
            li.classList.add('header-item');
            li.classList.add('expanded');
            if (level < foldLevel) {
                li.classList.add('expanded');
            }
            const span = document.createElement('span');
            span.classList.add('chapter-link-wrapper');
            const a = document.createElement('a');
            span.appendChild(a);
            a.href = '#' + header.id;
            a.classList.add('header-in-summary');
            filterHeader(header.children[0], a);
            a.addEventListener('click', headerThresholdClick);
            const nextHeader = headers[i + 1];
            if (nextHeader !== undefined) {
                const nextLevel = parseInt(nextHeader.tagName.charAt(1));
                if (nextLevel > level && level >= foldLevel) {
                    const toggle = document.createElement('a');
                    toggle.classList.add('chapter-fold-toggle');
                    toggle.classList.add('header-toggle');
                    toggle.addEventListener('click', () => {
                        li.classList.toggle('expanded');
                    });
                    const toggleDiv = document.createElement('div');
                    toggleDiv.textContent = '❱';
                    toggle.appendChild(toggleDiv);
                    span.appendChild(toggle);
                    headerToggles.push(li);
                }
            }
            li.appendChild(span);

            const currentParent = stack[stack.length - 1];
            currentParent.ol.appendChild(li);
        }

        const onThisPage = document.createElement('div');
        onThisPage.classList.add('on-this-page');
        onThisPage.append(stack[0].ol);
        const activeItemSpan = activeSection.parentElement;
        activeItemSpan.after(onThisPage);
    });

    document.addEventListener('DOMContentLoaded', reloadCurrentHeader);
    document.addEventListener('scroll', reloadCurrentHeader, { passive: true });
})();

