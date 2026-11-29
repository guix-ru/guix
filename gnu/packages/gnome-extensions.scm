;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2019-2026 Liliana Marie Prikler <liliana.prikler@gmail.com>
;;; Copyright © 2019-2020 Tobias Geerinckx-Rice <me@tobias.gr>
;;; Copyright © 2020, 2023, 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>
;;; Copyright © 2025-2026 aurtzy <aurtzy@gmail.com>
;;; Copyright © 2025-2026 Noé Lopez <noelopez@free.fr>
;;; Copyright © 2020 Alex Griffin <a@ajgrf.com>
;;; Copyright © 2020 Ekaitz Zarraga <ekaitz@elenq.tech>
;;; Copyright © 2020 Jack Hill <jackhill@jackhill.us>
;;; Copyright © 2020 Pierre Neidhardt <mail@ambrevar.xyz>
;;; Copyright © 2021 Maxime Devos <maximedevos@telenet.be>
;;; Copyright © 2021 Songlin Jiang <hollowman@hollowman.ml>
;;; Copyright © 2022 Charles <charles.b.jackson@protonmail.com>
;;; Copyright © 2022 Eric Bavier <bavier@posteo.net>
;;; Copyright © 2022 kiasoc5 <kiasoc5@disroot.org>
;;; Copyright © 2022 Mathieu Othacehe <othacehe@gnu.org>
;;; Copyright © 2022 Sughosha <sughosha@proton.me>
;;; Copyright © 2022 terramorpha <terramorpha@cock.li>
;;; Copyright © 2022, 2025 Trevor Richards <trev@trevdev.ca>
;;; Copyright © 2022 tiantian <typ22@foxmail.com>
;;; Copyright © 2023 Eidvilas Markevičius <markeviciuseidvilas@gmail.com>
;;; Copyright © 2023 Sergio Pastor Pérez <sergio.pastorperez@outlook.es>
;;; Copyright © 2024 Vivien Kraus <vivien@planete-kraus.eu>
;;; Copyright © 2025 Nicolas Graves <ngraves@ngraves.fr>
;;; Copyright © 2025 Trevor Arjeski <tmarjeski@gmail.com>
;;; Copyright © 2026 Douglas Deslauriers <Douglas.Deslauriers@vector.com>
;;; Copyright © 2026 Hugo Buddelmeijer <hugo@buddelmeijer.nl>
;;; Copyright © 2026 Ian Henderson <ianhenderson@pm.me>

(define-module (gnu packages gnome-extensions)
  #:use-module (guix build-system meson)
  #:use-module (guix build-system gnu)
  #:use-module (guix build-system copy)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (gnu packages)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages gettext)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages gtk)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages ibus)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages ssh)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages xml)
  #:use-module (gnu packages xorg)
  #:use-module (gnu packages web))

;; Note: keep this module alphabetically sorted.

(define-public gnome-shell-extension-appindicator
  (package
    (name "gnome-shell-extension-appindicator")
    (version "66")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url
                     "https://github.com/ubuntu/gnome-shell-extension-appindicator")
                    (commit (string-append "v" version))))
              (sha256
               (base32
                "092l6hiz78qbmqm446bscj76kmzadm1ibq1i3m1s3pr0wdh2a29x"))
              (file-name (git-file-name name version))))
    (build-system meson-build-system)
    (native-inputs (list jq gettext-minimal
                         `(,glib "bin")))
    (synopsis "Adds KStatusNotifierItem support to GNOME Shell")
    (description "This extension integrates Ubuntu AppIndicators
and KStatusNotifierItems (KDE's successor of the systray) into
GNOME Shell.")
    (home-page "https://github.com/ubuntu/gnome-shell-extension-appindicator/")
    (license license:gpl2+)))

(define-public gnome-shell-extension-blur-my-shell
  (package
    (name "gnome-shell-extension-blur-my-shell")
    (version "78")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/aunetx/blur-my-shell")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "01c3zqxqf82ws6bpvbj8ffa2jif2sfkf4a2i6iv708yw6hich3hs"))))
    (build-system copy-build-system)
    (arguments
     '(#:install-plan
       (let ((extension "share/gnome-shell/extensions/blur-my-shell@aunetx"))
         `(("src/" ,extension)
           ("resources/" ,extension
            #:include-regexp ("\\.svg$" "\\.ui"))
           ("." ,extension
            #:exclude-regexp ("src/" "resources/")
            #:include-regexp ("\\.js(on)?$" "\\.css$" "\\.ui$" "\\.png$"
                              "\\.xml$" "\\.compiled$"))))
       #:phases
       (modify-phases %standard-phases
         (add-after 'unpack 'compile-schemas
           (lambda _
             (with-directory-excursion "schemas"
               (invoke "glib-compile-schemas" ".")))))))
    (native-inputs
     (list (list glib "bin"))) ; for glib-compile-schemas
    (home-page "https://github.com/aunetx/blur-my-shell")
    (synopsis "Blurs different parts of the GNOME Shell")
    (description "Blur My Shell adds a blur look to different parts of the
GNOME Shell, including the top panel, dash and overview.")
    (license license:gpl3)))

(define-public gnome-shell-extension-burn-my-windows
  (package
    (name "gnome-shell-extension-burn-my-windows")
    (version "49")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Schneegans/Burn-My-Windows/")
             (commit (string-append "v" version))))
       (sha256
        (base32
         "1zr2vk0ah70gxxb0f36v6b1r6xs7apz68p9jlnpz5vc6ycsrnnpq"))
       (file-name (git-file-name name version))))
    (build-system copy-build-system)
    (arguments
     (list
      #:install-plan
      #~'(("." #$(string-append
                  "share/gnome-shell/extensions/"
                  "burn-my-windows@schneegans.github.com")
           #:include-regexp ("\\.js(on)?$" "\\.css$" "\\.ui$" "\\.png$"
                             "\\.xml$" "\\.compiled$" "\\.gresource$")))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'install 'compile-resources
            (lambda _
              (invoke "make" "resources/burn-my-windows.gresource")))
          (add-before 'install 'compile-schemas
            (lambda _
              (with-directory-excursion "schemas"
                (invoke "glib-compile-schemas" ".")))))))
    (native-inputs
     (list `(,glib "bin")))  ; for glib-compile-resources
    (home-page "https://github.com/Schneegans/Burn-My-Windows")
    (synopsis "Application closing effects extension")
    (description "Burn My Windows is a shell extension that stylizes the
animation of closing windowed applications.")
    (license license:gpl3)))

(define-public gnome-shell-extension-caffeine
  (package
    (name "gnome-shell-extension-caffeine")
    (version "61")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url
              "https://github.com/eonpatapon/gnome-shell-extension-caffeine")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0zqg46zqv3d1h0yyn5crxxy3n9hrs283i7bjzr83426r8irpi2vp"))))
    (build-system copy-build-system)
    (arguments
     (list
      #:install-plan
      #~'(("caffeine@patapon.info"
           "share/gnome-shell/extensions/caffeine@patapon.info"
           #:include-regexp ("icons" "locale" "preferences" "schemas"
                             "\\.js(on)?$")))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'install 'compile-schemas
            (lambda _
              (with-directory-excursion "caffeine@patapon.info/schemas"
                (invoke "glib-compile-schemas" ".")))))))
    (native-inputs (list `(,glib "bin")))
    (synopsis "Disable screensaver and auto suspend in Gnome")
    (description "This extension provides a quick setting toggle to enable or
disable the Gnome auto-suspend and screensaver.")
    (home-page "https://github.com/eonpatapon/gnome-shell-extension-caffeine")
    (license license:gpl2+)))

(define-public gnome-shell-extension-chromaleon
  (package
    (name "gnome-shell-extension-chromaleon")
    (version "2.5.2")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/Fabito02/ChromaLeon.git")
                     (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "14bg4ffim24ap6kaka0s2rlskzwxdb720ffb1x50iwi94idp0a2g"))))
    (build-system copy-build-system)
    (arguments
     (list
      #:install-plan
      #~'(("." "share/gnome-shell/extensions/user-accent-colors@fabito02"
           #:include-regexp
           ("\\.css$" "\\.js(on)?$" "schemas" "assets" "locale")))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'install 'compile-schemas
            (lambda _
              (with-directory-excursion "schemas"
                (invoke "glib-compile-schemas" ".")))))))
    (native-inputs (list `(,glib "bin")))
    (home-page "https://github.com/Fabito02/ChromaLeon")
    (synopsis "Set the accent color based on the wallpaper")
    (description "ChromaLeon is a GNOME Shell extension to change the GNOME
Shell, Adwaita, and icon accent colors dynamically based on the
current wallpaper.")
    (license license:gpl3+)))

(define-public gnome-shell-extension-clipboard-indicator
  (package
    (name "gnome-shell-extension-clipboard-indicator")
    (version "73")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url
                     (string-append
                      "https://github.com/Tudmotu/"
                      "gnome-shell-extension-clipboard-indicator"))
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "16dnb5jsyh1bvzi115ik9r99arrrhy62cm9xwngk696vrsdgsx21"))
              (modules '((guix build utils)))
              (snippet
               ;; Remove pre-compiled settings schemas and translations from
               ;; source, as they are generated as part of build. Upstream
               ;; includes them for people who want to run the software
               ;; directly from source tree.
               '(begin
                  (delete-file "schemas/gschemas.compiled")
                  (for-each delete-file
                            (find-files "locale" "\\.mo$"))))))
    (build-system copy-build-system)
    (arguments
     (list
      #:install-plan
      #~'(("." "share/gnome-shell/extensions/clipboard-indicator@tudmotu.com"
           #:include-regexp ("\\.css$" "\\.compiled$" "\\.js(on)?$" "\\.mo$" "\\.xml$")))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'install 'compile-schemas
            (lambda _
              (with-directory-excursion "schemas"
                (invoke "glib-compile-schemas" ".")))))))
    (native-inputs
     (list `(,glib "bin") gettext-minimal))
    (home-page "https://github.com/Tudmotu/gnome-shell-extension-clipboard-indicator")
    (synopsis "Clipboard manager extension for GNOME Shell")
    (description "Clipboard Indicator is a clipboard manager for GNOME Shell
that caches clipboard history.")
    (license license:expat)))

(define-public gnome-shell-extension-customize-ibus
  (package
    (name "gnome-shell-extension-customize-ibus")
    (version "94")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/openSUSE/Customize-IBus.git")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "13nly8sx91hdmclzc21hvwqmdcd5zi9frznkwh4dgg8k34bm69dm"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:make-flags
       #~(list (string-append "VERSION=" #$version)
               (string-append "INSTALLBASE=" #$output
                              "/share/gnome-shell/extensions"))
       #:tests? #f ; No test target
       #:phases
       #~(modify-phases %standard-phases
         (delete 'bootstrap)
         (delete 'configure))))
    (native-inputs
     (list gettext-minimal `(,glib "bin")))
    (propagated-inputs
     (list ibus))
    (home-page "https://github.com/openSUSE/Customize-IBus")
    (synopsis "GNOME Shell Extension for IBus Customization")
    (description "Customize IBus provides full customization of appearance,
behavior, system tray and input source indicator for IBus.")
    (license license:gpl3+)))

(define-public gnome-shell-extension-dash-to-dock
  (package
    (name "gnome-shell-extension-dash-to-dock")
    (version "110")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/micheleg/dash-to-dock")
                    (commit (string-append "extensions.gnome.org-v"
                                           version))))
              (sha256
               (base32
                "00f5447c21a5g212lv74pdbhzy3icylwhjdyb5kdi1xankq2rhab"))
              (file-name (git-file-name name version))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:tests? #f
      #:make-flags #~(list (string-append "INSTALLBASE="
                                          #$output
                                          "/share/gnome-shell/extensions"))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'bootstrap)
          (delete 'configure))))
    (native-inputs
     (list
      `(,glib "bin")
      intltool
      pkg-config
      sassc))
    (propagated-inputs
     (list glib))
    (synopsis "Transforms GNOME's dash into a dock")
    (description "This extension moves the dash out of the
overview, transforming it into a dock for easier application launching and
faster window switching.")
    (home-page "https://micheleg.github.io/dash-to-dock/")
    (license license:gpl2+)))

(define-public gnome-shell-extension-dash-to-panel
  (package
    (name "gnome-shell-extension-dash-to-panel")
    (version "74")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/home-sweet-gnome/dash-to-panel")
                    (commit (string-append "v" version))))
              (sha256
               (base32
                "1i8zj4039lzlprrmspwb25hgma0yr8678hkyhdwpqz2d2jbn210p"))
              (file-name (git-file-name name version))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:tests? #f
      #:make-flags #~(list (string-append "INSTALLBASE="
                                          #$output
                                          "/share/gnome-shell/extensions")
                           (string-append "VERSION="
                                          #$version))
       #:phases
       #~(modify-phases %standard-phases
           (delete 'bootstrap)
           (delete 'configure))))
    (native-inputs
     (list
      `(,glib "bin")
      intltool
      pkg-config))
    (propagated-inputs
     (list glib))
    (synopsis "Icon taskbar for GNOME Shell")
    (description "This extension moves the dash into the gnome main
panel so that the application launchers and system tray are combined
into a single panel, similar to that found in KDE Plasma and Windows 7+.")
    (home-page "https://github.com/home-sweet-gnome/dash-to-panel/")
    (license license:gpl2+)))

(define-public gnome-shell-extension-dock-ng
  (package
    (name "gnome-shell-extension-dock-ng")
    (version "1.2.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/ochi12/dock-ng")
                     (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0mwxl3i9hb4ln8m9i7y19w88i6nr6b5zb6zrrclgf7v0hrakym38"))))
    (build-system copy-build-system)
    (arguments
     (list
      #:install-plan
      #~'(("dock-ng@ochi12.github.com"
           "share/gnome-shell/extensions/dock-ng@ochi12.github.com"))))
    (native-inputs
     (list `(,glib "bin")
           intltool
           pkg-config))
    (propagated-inputs
     (list glib))
    (synopsis "Lightweight dock for GNOME Shell")
    (description "This package provides a lightweight, non-fixed, dock for GNOME
Shell, built on the dash.  It implements a batteries included approach, with
little configuration involved and a small feature set including adaptive
intellihide and multimonitor support.")
    (home-page "https://github.com/ochi12/dock-ng")
    (license license:gpl3+)))

(define-public gnome-shell-extension-focus-timer
  (package
    (name "gnome-shell-extension-focus-timer")
    (version "6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url
              "https://github.com/focustimerhq/gnome-shell-extension-focus-timer")
             (commit version)))
       (sha256
        (base32 "03qg95v753zwjj6qar08jb2pbi9gszpdgfr3wm4pmvncsrsnj5bj"))
       (file-name (git-file-name name version))))
    (build-system meson-build-system)
    (native-inputs
      (list gettext-minimal             ;for msgfmt
            `(,glib "bin")              ;for glib-compile-schemas
            pkg-config))
    (inputs
     (list gtk))
    (synopsis "Focus Timer GNOME shell extension")
    (description
     "Displays a timer indicator in the top bar, provides notifications,
screen overlays, automatic Do-Not-Disturb, and a lock screen widget in GNOME.
Requires the focus-timer application to be installed.")
    (home-page "https://github.com/focustimerhq/gnome-shell-extension-focus-timer")
    (license license:gpl3+)))

(define-public gnome-shell-extension-gsconnect
  (package
    (name "gnome-shell-extension-gsconnect")
    (version "74")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url (string-append "https://github.com/GSConnect"
                                        "/gnome-shell-extension-gsconnect.git"))
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1l09y7skgamacm1pckn6iq2zrdq57g44i3cg0ri67fxynk0kndb9"))))
    (build-system meson-build-system)
    (arguments
     (list
      #:tests? #f ;; every test fails
      #:configure-flags
      #~(let ((out #$output)
              (gnome-shell #$(this-package-input "gnome-shell"))
              (openssh #$(this-package-input "openssh"))
              (openssl #$(this-package-input "openssl")))
          (list
           (string-append "-Dgnome_shell_libdir=" gnome-shell "/lib")
           (string-append "-Dopenssl_path=" openssl "/bin/openssl")
           (string-append "-Dsshadd_path=" openssh "/bin/ssh-add")
           (string-append "-Dsshkeygen_path=" openssh "/bin/ssh-keygen")
           (string-append "-Dsession_bus_services_dir=" out "/share/dbus-1/services")))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'skip-post-installation
            (lambda _
              (substitute* "meson.build"
                (("gtk_update_icon_cache: true")
                 "gtk_update_icon_cache: false")
                (("update_desktop_database: true")
                 "update_desktop_database: false"))))
          ;; TODO: Remove after 'patch-shebangs is fixed to handle '/usr/bin/env -S'
          ;; shebangs (see bug#74450).
          (add-after 'unpack 'patch-gjs-shebangs
            (lambda* (#:key inputs #:allow-other-keys)
              (for-each (lambda (file)
                          (substitute* file
                            (("^#!/usr/bin/env -S gjs.*$")
                             (string-append
                              "#!" (search-input-file inputs "/bin/gjs") " -m"))))
                        '("installed-tests/minijasmine"
                          "src/service/nativeMessagingHost.js"
                          "src/service/daemon.js"
                          "webextension/gettext.js"))))
          (add-after 'unpack 'patch-gsconnect-preferences
            (lambda* (#:key inputs #:allow-other-keys)
              (call-with-output-file "src/gsconnect-preferences"
                (lambda (port)
                  (display (string-append
                            "#!/usr/bin/env sh\n"
                            "exec " (search-input-file inputs "/bin/gjs")
                            " -m " #$output "/share/gnome-shell"
                            "/extensions/gsconnect@andyholmes.github.io"
                            "/gsconnect-preferences.js\n")
                           port)))))
          (add-before 'configure 'fix-paths
            (lambda* (#:key inputs #:allow-other-keys)
              (let ((gapplication (search-input-file inputs "/bin/gapplication"))
                    (gi-typelib-path (getenv "GI_TYPELIB_PATH")))
                (for-each
                 (lambda (file)
                   (substitute* file
                     (("gapplication") gapplication)))
                 '("data/org.gnome.Shell.Extensions.GSConnect.desktop.in"
                   "data/org.gnome.Shell.Extensions.GSConnect.Preferences.desktop.in"))
                (for-each (lambda (file)
                            (with-atomic-file-replacement
                             file
                             (lambda (input output)
                               (display
                                (string-append
                                 "import GIRepository from 'gi://GIRepository';\n"
                                 "const repo ="
                                 " GIRepository.Repository.dup_default();\n"
                                 "'" gi-typelib-path "'.split(':')"
                                 ".forEach(path => repo"
                                 ".prepend_search_path(path));\n")
                                output)
                               (dump-port input output))))
                          '("src/extension.js" "src/prefs.js"))
                (substitute* (list "src/prefs.js" "src/service/daemon.js")
                  (("spawnv\\(\\['gjs'")
                   (string-append
                    "spawnv(['" (search-input-file inputs "/bin/gjs") "'"))))))
          (add-after 'install 'wrap-programs
            (lambda _
              (let* ((out #$output)
                     (gsconnect-dir (string-append
                                     out "/share/gnome-shell/extensions"
                                     "/gsconnect@andyholmes.github.io"))
                     (service-dir (string-append gsconnect-dir "/service"))
                     (gi-typelib-path (getenv "GI_TYPELIB_PATH")))
                (wrap-program (string-append gsconnect-dir "/gsconnect-preferences")
                  `("GI_TYPELIB_PATH" ":" prefix (,gi-typelib-path)))
                (wrap-program (string-append service-dir "/daemon.js")
                  `("GI_TYPELIB_PATH" ":" prefix (,gi-typelib-path)))))))))
    (inputs
     (list
      at-spi2-core
      bash-minimal
      evolution-data-server
      gjs
      glib
      `(,glib "bin") ;for /bin/gapplication
      gsound
      gnome-shell
      gtk+
      nautilus
      openssh
      openssl
      python-pygobject
      upower))
    (native-inputs
     (list
      gettext-minimal
      gobject-introspection
      libxml2
      pkg-config))
    (home-page "https://github.com/GSConnect/gnome-shell-extension-gsconnect/wiki")
    (synopsis "Connect GNOME Shell with your Android phone")
    (description "GSConnect is a complete implementation of KDE Connect
especially for GNOME Shell, allowing devices to securely share content, like
notifications or files, and other features like SMS messaging and remote
control.")
    (license license:gpl2)))

(define-public gnome-shell-extension-hot-edge
  (package
    (name "gnome-shell-extension-hot-edge")
    (version "27")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jdoda/hotedge")
             (commit "90e9cdd6f2a171a676a96a4e6ad0126316317e4d")))
       (file-name (git-file-name name version))
       (sha256
        (base32 "08jqz6n04yvqa77930sghgip5qfj8i4dm8wsm5cqjc4sqm4pn9yy"))))
    (build-system copy-build-system)
    (arguments
     (list
      #:install-plan
      #~'(("." "share/gnome-shell/extensions/hotedge@jonathan.jdoda.ca"
           #:include-regexp ("\\.css$" "\\.js(on)?$" "schemas")))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'install 'compile-schemas
            (lambda _
              (with-directory-excursion "schemas"
                (invoke "glib-compile-schemas" ".")))))))
    (native-inputs (list `(,glib "bin")))
    (synopsis "Add a hot edge to the bottom of the screen in Gnome")
    (description
     "Add a hot edge that activates the overview to the bottom of the screen.
This provides a better mouse-based workflow and can be an alternative to a dock.")
    (home-page "https://github.com/jdoda/hotedge")
    (license license:gpl2+)))

(define-public gnome-shell-extension-just-perfection
  (package
    (name "gnome-shell-extension-just-perfection")
    (version "37.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://gitlab.gnome.org/jrahmatzadeh/just-perfection/")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "04vhbz7pza2bijn7cyi8ga4dsb0gg42jwpafnpf395b0lrkik5vj"))))
    (build-system copy-build-system)
    (arguments
     (list
      #:install-plan
      #~'(("src"
           "share/gnome-shell/extensions/just-perfection-desktop@just-perfection"
           #:include-regexp ("stylesheet\\.css$"
                             "\\.js(on)?$" "\\.compiled$" "\\.gresource$"))
          ("locale"
           "share/gnome-shell/extensions/just-perfection-desktop@just-perfection/"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'drop-executable-bits
            (lambda _
              (for-each
               (lambda (file)
                 (let ((stat (lstat file)))
                   (chmod file (logand (stat:mode stat) (lognot #o111)))))
               (find-files "." #:directories? #f))))
          (add-before 'install 'build
            (lambda _
              (invoke "glib-compile-schemas" "src/schemas")
              (invoke "glib-compile-resources" "src/data/resources.gresource.xml"
                      "--sourcedir=src/data"
                      "--target=src/resources.gresource")
              (for-each
               (lambda (file)
                 (let* ((base (basename file))
                        (noext (substring base 0 (- (string-length base) 3)))
                        (dest (string-append "locale/" noext "/LC_MESSAGES/"))
                        (out (string-append dest "just-perfection.mo")))
                   (mkdir-p dest)
                   (invoke "msgfmt" "-c" file "-o" out)))
               (find-files "po" "\\.po$")))))))
    (native-inputs
     (list `(,glib "bin") gettext-minimal))
    (home-page "https://gitlab.gnome.org/jrahmatzadeh/just-perfection")
    (synopsis "Customize GNOME Shell behaviour")
    (description "Just Perfection allows you to change various settings, that
GNOME Shell itself does not provide out of the box, such as the ability to hide
certain elements or change animation speeds.")
    (license license:gpl3)))

(define-public gnome-shell-extension-night-theme-switcher
  (package
    (name "gnome-shell-extension-night-theme-switcher")
    (version "83")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url
              "https://gitlab.com/rmnvgr/nightthemeswitcher-gnome-shell-extension")
             (commit version)))
       (sha256
        (base32 "10rax7c7nzcvn98vlcfmz4kjh32gzl6gq4lzkwyh1gcw3wmbzgag"))
       (file-name (git-file-name name version))))
    (build-system meson-build-system)
    (native-inputs (list pkg-config (list glib "bin")))
    (synopsis "Automatic theme switcher for GNOME Shell")
    (description
     "Automatically toggle your GNOME desktop's color scheme between light and
dark, switch backgrounds and run custom commands at sunset and sunrise.")
    (home-page "https://nightthemeswitcher.romainvigier.fr")
    (license license:gpl2+)))

(define-public gnome-shell-extension-noannoyance
  ;; There are different forks of the NoAnnoyance extension. This is the one
  ;; named “NoAnnoyance (fork)” at
  ;; https://extensions.gnome.org/extension/6109/noannoyance-fork/ because it
  ;; supports newer GNOME Shell versions than the previously used “NoAnnoyance
  ;; v2”.
  (let ((commit "8312e010908119b0b0a744c27e661c89b35eddb7")
        ;; “NoAnnoyance v2” version 17 correlates with
        ;; c6804a47063659f9f48d13a0942b78ce98aac72b, from which we count
        ;; commits.
        (revision "23"))
    (package
      (name "gnome-shell-extension-noannoyance")
      (version (git-version "17" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://github.com/jirkavrba/noannoyance")
                      (commit commit)))
                (sha256
                 (base32
                  "1pf575pwm304cn4kdjdjcxiyjsggmkcy9mrar901an0xr4vbm3pg"))
                (file-name (git-file-name name version))))
      (build-system copy-build-system)
      (arguments
       (list
        #:install-plan
        #~'(("." "share/gnome-shell/extensions/noannoyance-fork@vrba.dev"))
        #:phases
        #~(modify-phases %standard-phases
            (add-before 'install 'compile-schemas
              (lambda _
                (with-directory-excursion "schemas"
                  (invoke "glib-compile-schemas" ".")))))))
      (native-inputs (list `(,glib "bin")))
      (synopsis "Remove 'Window is ready' annotation")
      (description "One of the many extensions that remove this message.
It uses ES6 syntax and claims to be more actively maintained than others.")
      (home-page "https://extensions.gnome.org/extension/2182/noannoyance/")
      (license license:gpl2))))

(define-public gnome-shell-extension-paperwm
  (package
    (name "gnome-shell-extension-paperwm")
    (version "51.0.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/paperwm/PaperWM")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0zm849rcz3s23dc9sd3s75c8qzs2zyjsz7jjba3j3zl2afh6nkcv"))
              (snippet
               '(begin (delete-file "schemas/gschemas.compiled")))))
    (build-system copy-build-system)
    (arguments
     (list
      #:install-plan
      #~'(("." "share/gnome-shell/extensions/paperwm@paperwm.github.com"
           #:include-regexp ("\\.js(on)?$" "\\.css$" "\\.ui$" "\\.png$"
                             "\\.xml$" "\\.compiled$" "\\.svg$")))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'install 'compile-schemas
            (lambda _
              (with-directory-excursion "schemas"
                (invoke "make")))))))
    (native-inputs
     (list `(,glib "bin"))) ; for glib-compile-schemas
    (home-page "https://github.com/paperwm/PaperWM")
    (synopsis "Tiled scrollable window management for GNOME Shell")
    (description "PaperWM is an experimental GNOME Shell extension providing
scrollable tiling of windows and per monitor workspaces.  It's inspired by paper
notebooks and tiling window managers.")
    (license license:gpl3)))

(define-public gnome-shell-extension-radio
  (let ((commit "860e55b9e704eb3dde43e6bbeccec5748242498e")
        (revision "0"))
    (package
      (name "gnome-shell-extension-radio")
      (version (git-version "24" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                       (url
                        "https://github.com/hslbck/gnome-shell-extension-radio")
                       (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "196lgy4jkxyqbbpd8iz1d6ldvpabdmz34c0bxb5rmwrrmjhnn1w3"))))
      (build-system copy-build-system)
      (arguments
       (list
        #:install-plan #~'(("radio@hslbck.gmail.com"
                            "/share/gnome-shell/extensions/"))
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'unpack 'fix-metadata
              (lambda _
                (substitute* "radio@hslbck.gmail.com/metadata.json"
                  (("shell-version.*47\"" all)
                   (string-append all ", \"48\", \"49\", \"50\"")))))
            (add-before 'install 'glib-compile-schemas
              (lambda _
                (invoke "glib-compile-schemas"
                        "radio@hslbck.gmail.com/schemas"))))))
      (native-inputs (list `(,glib "bin")))
      (home-page "https://github.com/hslbck/gnome-shell-extension-radio")
      (synopsis "Internet radio for GNOME Shell")
      (description "This extension implements an internet radio player
directly inside GNOME Shell.  It can manage stations and play streams.")
      (license license:gpl3+))))

(define-public gnome-shell-extension-unite-shell
  (package
    (name "gnome-shell-extension-unite-shell")
    (version "85")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/hardpixel/unite-shell")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0r2y3axz6gcranmvsyaiyj61rm3pvz7kjav8g3iivfwr5iil7pj8"))))
    (build-system copy-build-system)
    (native-inputs (list `(,glib "bin") gettext-minimal))
    (inputs (list xprop))
    (arguments
     (list #:install-plan ''(("./unite@hardpixel.eu"
                              "share/gnome-shell/extensions/unite@hardpixel.eu"))
           #:phases #~(modify-phases %standard-phases
                        (add-after 'unpack 'patch-xprop-bin
                          (lambda _
                            (substitute* "unite@hardpixel.eu/window.js"
                              (("xprop")
                               (string-append #$(this-package-input "xprop")
                                              "/bin/xprop")))))
                        (add-before 'install 'compile-schemas
                          (lambda _
                            (with-directory-excursion "unite@hardpixel.eu/schemas"
                              (invoke "glib-compile-schemas" ".")))))))
    (home-page "https://github.com/hardpixel/unite-shell")
    (synopsis "Top panel and window decoration extension for GNOME Shell")
    (description
     "Unite is a GNOME Shell extension which makes a few layout
tweaks to the top panel and removes window decorations to make it look like
Ubuntu Unity Shell.")
    (license license:gpl3)))

(define-public gnome-shell-extension-v-shell
  (package
    (name "gnome-shell-extension-v-shell")
    (version "51.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/G-dH/vertical-workspaces")
             (commit (string-append "v" version))))
       (sha256
        (base32
         "12v1zs7np7gxjf9h1abhpgkxkzj709kr0wq62ka8p0fzbcrhxyv8"))
       (file-name (git-file-name name version))))
    (build-system copy-build-system)
    (arguments
     (list
      #:install-plan
      #~'(("." #$(string-append
                  "share/gnome-shell/extensions/"
                  "vertical-workspaces@G-dH.github.com")
           #:include-regexp ("\\.js(on)?$" "\\.css$" "\\.ui$" "\\.png$"
                             "\\.xml$" "\\.compiled$" "\\.gresource$")))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'install 'build
            (lambda _
              (invoke "make" "all"))))))
    (native-inputs
     (list gettext-minimal `(,glib "bin")))
    (home-page "https://github.com/G-dH/vertical-workspaces")
    (synopsis "Shell configuration with horizontal or vertical workspaces")
    (description "V-Shell (Vertical Workspaces) lets the user configure different parts of the
shell, including panels, corners, workspaces.")
    (license license:gpl3)))

(define-public gnome-shell-extension-vitals
  (package
    (name "gnome-shell-extension-vitals")
    (version "86.0.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/corecoding/Vitals")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "12xfc7kcsb2iswav2qpnpbawg7a8qf9dyjvm6yjj60yqd5lxf3y3"))
              (modules '((guix build utils)))
              (snippet '(begin
                          (for-each delete-file
                                    (find-files "locale" "\\.mo$"))))))
    (build-system copy-build-system)
    (native-inputs (list `(,glib "bin") gettext-minimal))
    (inputs (list libgtop))
    (arguments
     (list #:modules '((guix build copy-build-system)
                       (guix build utils)
                       (ice-9 string-fun))
           #:phases #~(modify-phases %standard-phases
                        (add-before 'install 'compile-schemas
                          (lambda _
                            (invoke "glib-compile-schemas" "--strict"
                                    "schemas")))
                        (add-before 'install 'compile-locales
                          (lambda _
                            (for-each (lambda (file)
                                        (let ((destfile (string-replace-substring
                                                         file ".po" ".mo")))
                                          (invoke "msgfmt" "-c" file "-o"
                                                  destfile)))
                                      (find-files "locale" "\\.po$")))))
           #:install-plan #~'(("."
                               "share/gnome-shell/extensions/Vitals@CoreCoding.com"
                               #:include-regexp ("\\.js(on)?$" "\\.css$"
                                                 "\\.ui$"
                                                 "\\.svg$"
                                                 "\\.xml$"
                                                 "\\.mo$"
                                                 "\\.compiled$")))))
    (home-page "https://github.com/corecoding/Vitals")
    (synopsis
     "GNOME Shell extension displaying computer resource/sensor stats")
    (description
     "Vitals is a GNOME Shell extension that can display the computer
temperature, voltage, fan speed, memory usage and CPU load from the top menu
bar of the GNOME Shell.")
    (license license:gpl2+)))

(define-public gnome-shell-extension-weather-oclock
  (package
    (name "gnome-shell-extension-weather-oclock")
    (version "51.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/CleoMenezesJr/weather-oclock")
                     (commit (string-append "v" version))))
              (sha256
               (base32
                "0jpmpz48yb17xb7kzbbszmsnjgjxh1vm54w3cfsdpajgx8swrqiw"))
              (file-name (git-file-name name version))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:tests? #f                       ; no tests
      #:make-flags #~(list (string-append "INSTALLBASE="
                                          #$output
                                          "/share/gnome-shell/extensions"))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'bootstrap)
          (delete 'configure))))
    (native-inputs (list `(,glib "bin")))
    (synopsis "GNOME Shell extension to show the weather next the clock")
    (description "Weather O'Clock is an extension that adds the current weather
 next to the clock on the top bar of the GNOME Shell.")
    (home-page "https://github.com/CleoMenezesJr/weather-oclock")
    (license license:gpl3+)))

(define-public gnome-shell-extension-window-is-ready-remover
  (let ((commit "708f994b1b9492119bdc2abc927096d7abe16860")
        (revision "0"))
   (package
    (name "gnome-shell-extension-window-is-ready-remover")
    (version (git-version "27" revision commit)) ; version from metadata.json
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/nunofarruca/WindowIsReady_Remover")
                     (commit commit)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0lb5j0gwi8w935k5c7piphgw1mbryfmcm2n9qdb6c3irry9400rh"))))
    (build-system copy-build-system)
    (arguments
     (list #:install-plan
           #~'(("windowIsReady_Remover@nunofarruca@gmail.com"
                "share/gnome-shell/extensions/"))))
    (home-page "https://github.com/nunofarruca/WindowIsReady_Remover")
    (synopsis "Remove 'Window is ready' notification")
    (description "This extension removes the 'Window is ready' notification
and disables it by disconnecting the shell's signal handler.")
    (license license:asl2.0))))
