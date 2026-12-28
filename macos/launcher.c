/* launcher.c --- Relocatable macOS launcher for standalone LispM UI apps

   Copyright (C) 2026  Ryan.K
   SPDX-License-Identifier: AGPL-3.0-or-later

   A standalone LispM UI .app bundle embeds GNU Emacs beside this launcher
   in Contents/MacOS/Emacs and places the app's isolated init files, Lisp
   libraries, and declared resources under Contents/Resources/app/.

   At launch time, this executable resolves its own location via
   _NSGetExecutablePath so the .app bundle can be moved anywhere, including
   paths containing spaces.  It strips inherited Emacs search-path variables,
   exports bundle-relative paths, and execs the bundled Emacs with
   --no-site-file, --no-site-lisp, and --init-directory pointing inside the
   bundle so macOS preserves the app's process identity and icon.  */

#include <limits.h>
#include <mach-o/dyld.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#ifndef LISPM_APP_BUNDLE_ID
#define LISPM_APP_BUNDLE_ID ""
#endif

static int
join_path (char *buffer, size_t size, const char *base, const char *suffix)
{
  int written = snprintf (buffer, size, "%s/%s", base, suffix);
  return (written < 0 || (size_t) written >= size) ? -1 : 0;
}

int
main (int argc, char *argv[])
{
  char self[PATH_MAX];
  char resolved[PATH_MAX];
  char contents[PATH_MAX];
  char emacs_path[PATH_MAX];
  char app_root[PATH_MAX];
  char init_dir[PATH_MAX];
  char resources_dir[PATH_MAX];
  char init_opt[PATH_MAX + sizeof "--init-directory="];
  uint32_t size = sizeof self;
  char *slash;
  char **arguments;
  int i;

  if (_NSGetExecutablePath (self, &size) != 0 || realpath (self, resolved) == NULL)
    {
      fputs ("lispm-app: cannot locate own executable\n", stderr);
      return 1;
    }

  /* Strip executable name -> Contents/MacOS */
  slash = strrchr (resolved, '/');
  if (slash == NULL)
    {
      fputs ("lispm-app: invalid executable path\n", stderr);
      return 1;
    }
  *slash = '\0';

  if (join_path (emacs_path, sizeof emacs_path, resolved, "Emacs") != 0)
    {
      fputs ("lispm-app: Emacs path is too long\n", stderr);
      return 1;
    }

  /* Strip /MacOS -> Contents */
  slash = strrchr (resolved, '/');
  if (slash == NULL)
    {
      fputs ("lispm-app: invalid bundle Contents path\n", stderr);
      return 1;
    }
  *slash = '\0';
  if (snprintf (contents, sizeof contents, "%s", resolved) >= (int) sizeof contents)
    {
      fputs ("lispm-app: bundle Contents path is too long\n", stderr);
      return 1;
    }

  if (join_path (app_root, sizeof app_root, contents, "Resources/app") != 0
      || join_path (init_dir, sizeof init_dir, app_root, "init") != 0
      || join_path (resources_dir, sizeof resources_dir, app_root, "resources") != 0)
    {
      fputs ("lispm-app: bundle resource path is too long\n", stderr);
      return 1;
    }

  if (snprintf (init_opt, sizeof init_opt, "--init-directory=%s", init_dir)
      >= (int) sizeof init_opt)
    {
      fputs ("lispm-app: init-directory option is too long\n", stderr);
      return 1;
    }

  /* Isolate from any host Emacs environment variables. */
  unsetenv ("EMACSLOADPATH");
  unsetenv ("EMACSDATA");
  unsetenv ("EMACSDOC");
  unsetenv ("EMACSPATH");

  setenv ("LISPM_APP_BUNDLE_DIR", app_root, 1);
  setenv ("LISPM_APP_RESOURCES_DIR", resources_dir, 1);
  if (LISPM_APP_BUNDLE_ID[0] != '\0')
    setenv ("LISPM_APP_BUNDLE_ID", LISPM_APP_BUNDLE_ID, 1);

  arguments = calloc ((size_t) argc + 4, sizeof *arguments);
  if (arguments == NULL)
    {
      fputs ("lispm-app: out of memory\n", stderr);
      return 1;
    }

  arguments[0] = emacs_path;
  arguments[1] = "--no-site-file";
  arguments[2] = "--no-site-lisp";
  arguments[3] = init_opt;
  for (i = 1; i < argc; i++)
    arguments[i + 3] = argv[i];
  arguments[argc + 3] = NULL;

  execv (emacs_path, arguments);
  perror ("lispm-app: cannot execute bundled Emacs");
  free (arguments);
  return 1;
}
