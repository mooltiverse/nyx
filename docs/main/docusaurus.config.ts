import {themes as prismThemes} from 'prism-react-renderer';
// Import the custom project variables
import {project} from './src/data/projectVariables';

export default {
  // These are the site global metadata attributes
  title: 'Nyx',
  tagline: 'The one stop semantic release tool',
  favicon: 'img/mooltiverse-icon-color-64x64.png',
  url: 'https://mooltiverse.github.io/',
  baseUrl: '/nyx/',

  // Publish all the URLs with the trailing slash, as the hosting service does,
  // otherwise the canonical URLs and those in the site map are redirected.
  // See https://docusaurus.io/docs/api/docusaurus-config#trailingSlash
  trailingSlash: true,

  organizationName: 'mooltiverse',
  projectName: 'nyx',

  // Keep search engines away when authentication is enabled (see 'customFields'
  // below), because the generated HTML files include the page contents, which are
  // needed to build the local search index. This also disables the site map.
  noIndex: !!process.env.GOOGLE_CLIENT_ID,

  // The directories whose contents are copied as they are to the root of the
  // site. These assets can be imported by the build scripts and published
  // under their own names, without the content hash Docusaurus adds to the
  // files linked from Markdown, so that others can reference them by name.
  // See:
  // - https://docusaurus.io/docs/static-assets
  //
  // Please note that these paths require to start with `pathname:/` in order to
  // be recognized as static resource paths by Docusaurus.
  // This is done by the 'staticAssets' remark plugin, which must be registered
  // among the 'beforeDefaultRemarkPlugins' to run before Docusaurus processes
  // images and links.
  // Thanks to the plugin, we can author the contents of local Markdown files
  // regardless of how they will be published (so we can us local relative paths)
  // and let the plugin take care of translating the paths.
  //
  // See:
  // - src/remark/staticAssets.ts
  staticDirectories: ['static'],

  // These attributes define the behavior when encountering broken links.
  // Allowed values are: 'ignore' | 'log' | 'warn' | 'throw'.
  // 'throw' means 'raise an error', which is the safest to avoid publishing
  // broken links.
  //
  // See also 'siteConfig.markdown.hooks.onBrokenMarkdownLinks'.
  onBrokenLinks: 'throw',
  onBrokenAnchors: 'throw',
  onDuplicateRoutes: 'throw',

  // Configure the site internationalization.
  // English is just enough in most cases.
  // For more see:
  // - https://docusaurus.io/docs/i18n/introduction
  i18n: {
    defaultLocale: 'en',
    locales: ['en'],
  },

  // Configure the site to use custom fonts (Noto: https://fonts.google.com/noto)
  // unless they are installed locally.
  // Installing the fonts locally is safer (also for GDPR purposes) and can be done
  // by running 'npm i @fontsource/noto-sans' (the font name changes according to the
  // font you want to install). You can check out if if the fonts are locally installed
  // in the package.json.
  headTags: [
    // Here we comment out the following blocks because we actually install the font locally.
    /*{
      tagName: 'link',
      attributes: {
        rel: 'preconnect',
        href: 'https://fonts.googleapis.com',
      },
    },*/
    /*{
      tagName: 'link',
      attributes: {
        rel: 'preconnect',
        href: 'https://fonts.gstatic.com',
        crossorigin: 'anonymous',
      },
    },*/
    /*{ // Install the Noto font (https://fonts.google.com/noto)
      tagName: 'link',
      attributes: {
        rel: 'stylesheet',
        href: 'https://fonts.googleapis.com/css2?family=Noto+Sans:wght@400;700&display=swap',
      },
    },*/
  ],

  // Markdown configuration.
  // For more see:
  // - https://docusaurus.io/docs/api/docusaurus-config#markdown
  markdown: {
    // Make Docusaurus select the markdown parser to use based on each file
    // extension instead of using the default 'mdx' for all files.
    // This is required to avoid errors (i.e. not parsing square bracket links
    // correctly in plain .md files).
    format: 'detect',
    mermaid: true,

    hooks: {
      // These attributes define the behavior when encountering broken links.
      // Allowed values are: 'ignore' | 'log' | 'warn' | 'throw'.
      // 'throw' means 'raise an error', which is the safest to avoid publishing
      // broken links.
      // Cases when you may need to use values other than 'throw':
      // - the site uses drafts or unlisted pages (the front matter of some pages
      //   has the 'draft' or the 'unlisted' field set to 'true').
      //   When you have draft or unlisted pages Docusaurus fails to skip them in
      //   some internal pages (i.e. the '404.html') so you need to lower the
      //   check severity when building sites for production.
      onBrokenMarkdownLinks: 'throw',
      onBrokenMarkdownImages: 'throw',
    },
  },

  // Non Docusaurus fields
  customFields: {
    // When the GOOGLE_CLIENT_ID environment variable is set authentication
    // will be enabled using Google SSO.
    googleClientId: process.env.GOOGLE_CLIENT_ID,
    // Paths to exclude from authentication. You can use regular expressions.
    // Note that excluding these paths from authentication gives public access
    // to these resources, so use with extreme care.
    authExcludedPaths: [
      // Exclude lunr-search indexes from authentication otherwise the search
      // plugin won't work because it needs to load the search index locally
      // and it doesn't support authentication.
      // This is sub-optimal, but for now the information contained in the
      // lunr-search index is not considered critical.
      '/lunr-index(.*?).json'
    ],
  },

  // This is the configuration for themes.
  themes: [
    [
      '@docusaurus/theme-classic',
      {
        // Configuration for the 'theme-classic' plugin.
        // For more on the configuration of this plugin see:
        // - https://docusaurus.io/docs/api/themes/configuration
        // - https://docusaurus.io/docs/api/themes/@docusaurus/theme-classic
        //
        // In this configuration:
        // - 'infima-material-theme.css' is a proxy to the Material theme
        // - 'material-theme.css' contains the actual style variables. This
        //   file is generated and published by the Brand Kit project.
        //   For the latest version and artifacts please check out
        //   https://github.com/coheerence/brand-kit
        // - the default stylesheet ('custom.css') has been replaced by
        //   a simpler version, only used to override values for the local
        //   site, even those configured in other CSS files (becauuse it's
        //   loaded last)
        //
        // With this configuration, the Material theme is quickly replaceable
        // by just replacing the 'material-theme.css' file.
        // Note that 'material-theme.css' is also imported by
        // 'infima-material-theme.css', but we load it here too, so it's
        // better documented and its variables are globally accessible also
        // without the proxy.
        //
        // The Noto Sans font is self-hosted from the @fontsource/noto-sans package
        // instead of Google Fonts, so that visitors' browsers don't contact Google (GDPR).
        // Only the weights used by the site (400 and 700) are loaded.
        //
        // See the comments inside the stylesheets for more.
        customCss: [
          require.resolve('@fontsource/noto-sans/400.css'),
          require.resolve('@fontsource/noto-sans/700.css'),
          './src/css/infima-material-theme.css',
          './src/css/material-theme.css',
          './src/css/custom.css'
        ],
      },
    ],
    [
      require.resolve("docusaurus-lunr-search"),
      {
        // Configuration for the 'docusaurus-lunr-search' plugin.
        // For more on the configuration of this plugin see:
        // - https://github.com/praveenn77/docusaurus-lunr-search
        //
        // NOTE: The search box does not display when the site is rendered locally
        // (sometimes it displays but doesn't work and keeps showing a 'loading...'
        // message).
        // Only regular site builds show the search box.
        //
        // NOTE: in order to avoid build tasks to install the plugin locally,
        // i.e. by running 'npm install --save docusaurus-lunr-search',
        // we have added the plugin in the 'dependencies' section within the
        // 'package.json' file so that when we run the 'npm install' command
        // from Gradle scripts this plugin is installed along with all other
        // Node packages.
        //
        // NOTE: according to the docs this plugin should be configured under
        // the 'plugins' block but if we do so it just never displays.
        // Thanks to this issue about another local search plugin at
        // https://github.com/easyops-cn/docusaurus-search-local/issues/114#issuecomment-1236191485
        // we tried moving the configuration here under the 'themes' block
        // and it works, although we still don't know why.
        highlightResult: true,
      },
    ],
  ],

  // This is the configuration for plugins.
  plugins: [
    [
      '@docusaurus/plugin-content-pages',
      {
        // Configuration for the 'plugin-content-pages' plugin.
        // For more on the configuration of this plugin see:
        // - https://docusaurus.io/docs/api/plugins/@docusaurus/plugin-content-pages

        // Path to data on filesystem relative to site dir.
        // Components in this directory will be automatically converted to pages.
        path: 'pages',
        // Only for Markdown pages. Base URL to edit your site.
        // The final URL is computed by 'editUrl' + 'relativePostPath'.
        editUrl: 'https://github.com/mooltiverse/nyx/tree/main/docs/main/',
      },
    ],
    [
      '@docusaurus/plugin-content-docs',
      {
        // Configuration for the 'plugin-content-docs' plugin.
        // For more on the configuration of this plugin see:
        // - https://docusaurus.io/docs/api/plugins/@docusaurus/plugin-content-docs

        // Path to the docs content directory on the file system, relative to site directory.
        path: 'docs',
        // Base URL to edit your site. The final URL is computed by 'editUrl' + 'relativeDocPath'.
        editUrl: 'https://github.com/mooltiverse/nyx/tree/main/docs/main/',
        // Path to sidebar configuration. Use 'false' to disable sidebars,
        // or 'undefined' to create a fully autogenerated sidebar.
        sidebarPath: './sidebars.ts',
        // Whether sidebar categories are collapsible by default.
        sidebarCollapsible: true,
      },
    ],
    [
      '@docusaurus/plugin-sitemap',
      {
        // Configuration for the 'plugin-sitemap' plugin.
        // For more on the configuration of this plugin see:
        // - https://docusaurus.io/docs/api/plugins/@docusaurus/plugin-sitemap
        // Leave out the tag pages, which are just lists of links to other pages.
        ignorePatterns: ['**/tags/**'],
      }
    ],
  ],

  // This is the configuration for presets.
  presets: [
    // This configuration doesn't use presets.
  ],

  // This is the configuration for the theme.
  themeConfig: {
    // For more on the configuration of the theme see:
    // - https://docusaurus.io/docs/api/themes/configuration

    // This is the meta image URL for the site, relative to the site's "static" directory.
    // If the 'baseUrl' global attribute is other than '/', this path must also include
    // the 'baseUrl' as prefix. See https://docusaurus.io/docs/static-assets for more.
    //
    // This is the social card: the image shown in link previews by social networks and
    // messaging apps, never within the site. Docusaurus publishes it in the 'og:image' and
    // 'twitter:image' <meta> tags of all pages, unless a page sets its own 'image'.
    // The social card:
    // - is a 1200x630 PNG (SVG is generally not supported). Its size and alternative text are
    //   declared in the 'metadata' section below and must be kept aligned
    // - has its own background, regardless of the light/dark mode of the site
    // - keeps the logo within the central 630x630 pixels, as some apps crop it to a square
    // - is produced by the 'brand-kit' project, so any change must be made there
    // Apps cache link previews, so changes may take time to show up. Test the published card
    // on https://www.opengraph.xyz/.
    image: '/img/mooltiverse-social-card.png',
    // This is the metadata section also used for the Search Engine Optimization (SEO).
    // What goes here translates to <meta> tags
    // For more see:
    // - https://docusaurus.io/docs/seo
    metadata: [
      {property: 'og:image:width',  content: '1200'},
      {property: 'og:image:height', content: '630'},
      {property: 'og:image:alt',    content: 'Mooltiverse logo'},
    ],
    // Configuration for the light/dark color mode.
    // For more see:
    // - https://docusaurus.io/docs/api/themes/configuration#color-mode---dark-mode
    colorMode: {
      // Use the dark theme by default
      defaultMode: 'dark',
      disableSwitch: false,
      // If true, the user's system preference will be used instead of the defaultMode.
      respectPrefersColorScheme: true,
    },
    // Configuration for the announcement bar.
    // Uncomment this block and edit its attributes in case you need
    // to display an announcement on your site.
    // For more see:
    // - https://docusaurus.io/docs/api/themes/configuration#announcement-bar
    /*announcementBar: {
      content: 'This is the text of the announcement. You can use HTML tags here like <a target="_blank" rel="noopener noreferrer" href="#">this one</a>',
      textColor: '#091E42',
      backgroundColor: '#fafbfc',
      isCloseable: true,
    },*/
    // Configuration for the docs plugin within the theme.
    // This plugin also uses the sidebars defined in the 'sidebars.ts' file.
    // For more see:
    // - https://docusaurus.io/docs/api/themes/configuration#docs
    // - https://docusaurus.io/docs/sidebar
    docs: {
      versionPersistence: 'localStorage',
      sidebar: {
        hideable: true,
        autoCollapseCategories: false,
      },
    },
    // Configuration for the navbar within the theme.
    // For more see:
    // - https://docusaurus.io/docs/api/themes/configuration#navbar
    navbar: {
      title: 'Nyx',
      logo: {
        alt: 'Logo',
        src: 'img/mooltiverse-icon-gradient-color.svg',
      },
      // Configuration for the navbar items displayed on top of the site.
      // Note that internal links use the 'to' attribute to the local route,
      // with the 'baseUrl' will be automatically prepended to this value,
      // while external links use 'href'.
      // For more see:
      // - https://docusaurus.io/docs/api/themes/configuration#navbar-items
      items: [
        {
          // See the 'guideSidebar' in 'sidebars.ts' for the definition of this sidebar.
          type: 'docSidebar',
          label: 'User',
          sidebarId: 'userGuideSidebar',
          position: 'left',
        },
        {
          // See the 'developerGuideSidebar' in 'sidebars.ts' for the definition of this sidebar.
          type: 'docSidebar',
          label: 'Developer',
          sidebarId: 'developerGuideSidebar',
          position: 'left',
        },
        {
          // See the 'resourcesSidebar' in 'sidebars.ts' for the definition of this sidebar.
          type: 'docSidebar',
          label: 'Resources',
          sidebarId: 'resourcesSidebar',
          position: 'left',
        },
        {
          // Display the search box using the plugin configured above.
          // For more see:
          // - https://docusaurus.io/docs/api/themes/configuration#navbar-search
          //
          // NOTE: The search box does not display when the site is rendered locally.
          // Only regular site builds show the search box.
          type: 'search',
          position: 'right',
        },
      ],
    },
    // Configuration for the footer within the theme.
    // For more see:
    // - https://docusaurus.io/docs/api/themes/configuration#footer-1
    footer: {
      //style: 'dark',
      // Configuration for the footer links.
      // When using 'items' within 'links' elements are organized into columns.
      // Note that internal links use the 'to' attribute to the local route,
      // with the 'baseUrl' will be automatically prepended to this value,
      // while external links use 'href'.
      // For more see:
      // - https://docusaurus.io/docs/api/themes/configuration#footer-links
      links: [
        {
          title: 'Resources',
          items: [
            {
              label: 'Documentation',
              href: 'https://mooltiverse.github.io/nyx/',
            },
            {
              label: 'GitHub Repository',
              href: 'https://github.com/mooltiverse/nyx',
            },
            {
              label: 'GitHub Releases',
              href: 'https://github.com/mooltiverse/nyx/releases',
            },
            {
              label: 'Docker Images (Docker Hub)',
              href: 'https://hub.docker.com/r/mooltiverse/nyx',
            },
            {
              label: 'Docker Images (GitHub)',
              href: 'https://github.com/mooltiverse/nyx/pkgs/container/nyx',
            },
            {
              label: 'Maven Repository (GitHub)',
              href: 'https://github.com/orgs/mooltiverse/packages?repo_name=nyx',
            },
            {
              label: 'Gradle Plugin Repository',
              href: 'https://plugins.gradle.org/plugin/com.mooltiverse.oss.nyx',
            },
            {
              label: 'GoDoc Documentation',
              href: 'https://godocs.io/github.com/mooltiverse/nyx/src/go/nyx',
            },
            {
              label: 'Javadoc Documentation',
              href: 'https://javadoc.io/doc/com.mooltiverse.oss.nyx/java',
            },
            /*{ // The site map is built by the '@docusaurus/plugin-sitemap' plugin
              // and is only available on the live site
              label: 'Site Map',
              href: 'sitemap.xml',
            },*/
          ],
        },
        {
          title: 'Project',
          items: [
            {
              label: 'GitHub Issues',
              href: 'https://github.com/mooltiverse/nyx/issues',
            },
          ],
        },
        {
          title: 'Insights',
          items: [
            {
              label: 'GitHub Code Insights',
              href: 'https://github.com/mooltiverse/nyx/pulse',
            },
            {
              label: 'GitHub Actions',
              href: 'https://github.com/mooltiverse/nyx/actions',
            },
          ],
        },
        {
          title: 'Support',
          items: [
            {
              label: 'Examples',
              href: '/docs/resources/examples/',
            },
            {
              label: 'FAQ',
              href: '/docs/resources/faq/',
            },
            {
              label: 'Troubleshooting',
              href: '/docs/resources/troubleshooting/',
            },
            {
              label: 'Discussions',
              href: 'https://github.com/mooltiverse/nyx/discussions',
            },
          ],
        },
        {
          title: 'About',
          items: [
            {
              label: 'Release Notes',
              href: 'https://github.com/mooltiverse/nyx/releases',
            },
            {
              label: 'License',
              href: 'https://github.com/mooltiverse/nyx/blob/main/LICENSE.md',
            },
            {
              label: 'Contributing',
              href: 'https://github.com/mooltiverse/nyx/blob/main/CONTRIBUTING.md',
            },
            {
              label: 'Code of Conduct',
              href: 'https://github.com/mooltiverse/nyx/blob/main/CODE_OF_CONDUCT.md',
            },
          ],
        },
      ],
      copyright: `Copyright © ${new Date().getFullYear()} <a target="_blank" href="https://www.mooltiverse.com/">Mooltiverse</a>. Version ${project.version}. Built with <a target="_blank" href="https://docusaurus.io/">Docusaurus</a>.`,
    },
    prism: {
      theme: prismThemes.github,
      darkTheme: prismThemes.dracula,
      // Prism supports a limited set of languages by default. Here we extend
      // them to a broader range.
      // For more see:
      // - https://docusaurus.io/docs/markdown-features/code-blocks#supported-languages
      // - https://prismjs.com/#supported-languages
      // - https://github.com/FormidableLabs/prism-react-renderer/blob/master/packages/generate-prism-languages/index.ts#L9
      additionalLanguages: [
        'actionscript',
        'applescript',
        'asciidoc', //'adoc',
        'awk', //'gawk',
        'bash', //'sh', 'shell',
        'batch',
        'bison',
        'bnf', //'rbnf',
        'c',
        'clojure',
        'cmake',
        'cpp',
        'csharp', //'cs', 'dotnet',
        'css',
        'csv',
        'dart',
        'diff',
        //'django', //'jinja2',
        'dns-zone-file', //'dns-zone',
        'docker', //'dockerfile',
        'dot', //'gv',
        'ebnf',
        'eiffel',
        'elixir',
        'erlang',
        'excel-formula', //'xls', 'xlsx',
        'firestore-security-rules',
        'fsharp',
        'git',
        'go',
        'go-module', //'go-mod',
        'gradle',
        'graphql',
        'groovy',
        //'handlebars', //'hbs', 'mustache',
        'hcl',
        'hlsl',
        'http',
        'icon',
        'icu-message-format',
        'ignore', //'gitignore', 'hgignore', 'npmignore',
        'ini',
        'java',
        'javadoc',
        'javadoclike',
        'javascript', //'js',
        'javastacktrace',
        'jq',
        'js-extras',
        'js-templates',
        'jsdoc',
        'json', //'webmanifest',
        'json5',
        'jsonp',
        'jsstacktrace',
        'jsx',
        'kotlin', //'kt', 'kts',
        'latex', //'tex', 'context',
        'makefile',
        'markdown', //'md',
        'markup', //'html', 'xml', 'svg', 'mathml', 'ssml', 'atom', 'rss',
        'markup-templating',
        'mermaid',
        'mongodb',
        'nginx',
        'objectivec', //'objc',
        'perl',
        'php',
        'php-extras',
        'phpdoc',
        'plsql',
        'powerquery', //'pq', 'mscript',
        'powershell',
        'properties',
        'protobuf',
        'puppet',
        'python', //'py',
        'qsharp', //'qs',
        'r',
        'reason',
        'regex',
        'ruby', //'rb',
        'rust',
        'scheme',
        'smarty',
        //'shell-session', //'sh-session', 'shellsession'
        //'sparql', //'rq',
        'splunk-spl',
        'sql',
        'swift',
        'tcl',
        'textile',
        'toml',
        //'typescript', //'ts',
        'tsx',
        'tt2',
        'typoscript', //'tsconfig',
        'uri', //'url',
        'vim',
        'wasm',
        'wiki',
        'xml-doc',
        'yaml', //'yml',
      ],
    },
  },
};
