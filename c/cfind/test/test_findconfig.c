#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "common.h"
#include "config.h"
#include "test_findconfig.h"

void test_get_xfind_config_dir(void)
{
    printf("\ntest_get_xfind_config_dir()\n");

    char *original_xfind = getenv("XFIND_CONFIG_DIR");
    char *original_xdg = getenv("XDG_CONFIG_HOME");
    char *original_home = getenv("HOME");
    char xfind_value[MAX_PATH_LENGTH];
    char xdg_value[MAX_PATH_LENGTH];
    char home_value[MAX_PATH_LENGTH];

    if (original_xfind != NULL) {
        strncpy(xfind_value, original_xfind, MAX_PATH_LENGTH - 1);
        xfind_value[MAX_PATH_LENGTH - 1] = '\0';
    }
    if (original_xdg != NULL) {
        strncpy(xdg_value, original_xdg, MAX_PATH_LENGTH - 1);
        xdg_value[MAX_PATH_LENGTH - 1] = '\0';
    }
    if (original_home != NULL) {
        strncpy(home_value, original_home, MAX_PATH_LENGTH - 1);
        home_value[MAX_PATH_LENGTH - 1] = '\0';
    }

    setenv("XFIND_CONFIG_DIR", "/custom/xfind", 1);
    setenv("XDG_CONFIG_HOME", "/xdg", 1);
    char dest[MAX_PATH_LENGTH];
    get_xfind_config_dir(dest);
    assert(strcmp(dest, "/custom/xfind") == 0);

    setenv("XFIND_CONFIG_DIR", "", 1);
    get_xfind_config_dir(dest);
    assert(strcmp(dest, "/xdg/xfind") == 0);

    unsetenv("XFIND_CONFIG_DIR");
    setenv("XDG_CONFIG_HOME", "", 1);
    setenv("HOME", "/home/test", 1);
    get_xfind_config_dir(dest);
    assert(strcmp(dest, "/home/test/.config/xfind") == 0);

    if (original_xfind != NULL) {
        setenv("XFIND_CONFIG_DIR", xfind_value, 1);
    } else {
        unsetenv("XFIND_CONFIG_DIR");
    }
    if (original_xdg != NULL) {
        setenv("XDG_CONFIG_HOME", xdg_value, 1);
    } else {
        unsetenv("XDG_CONFIG_HOME");
    }
    if (original_home != NULL) {
        setenv("HOME", home_value, 1);
    } else {
        unsetenv("HOME");
    }
}
