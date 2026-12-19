/*
 * sleep.c - sleep built-in
 *
 * This file is part of zsh, the Z shell.
 *
 * Copyright (c) 2026 dana
 * All rights reserved.
 *
 * Permission is hereby granted, without written agreement and without
 * license or royalty fees, to use, copy, modify, and distribute this
 * software and to distribute modified versions of this software for any
 * purpose, provided that the above copyright notice and the following
 * two paragraphs appear in all copies of this software.
 *
 * In no event shall dana or the Zsh Development Group be liable
 * to any party for direct, indirect, special, incidental, or consequential
 * damages arising out of the use of this software and its documentation,
 * even if dana and the Zsh Development Group have been advised of
 * the possibility of such damage.
 *
 * dana and the Zsh Development Group specifically disclaim any
 * warranties, including, but not limited to, the implied warranties of
 * merchantability and fitness for a particular purpose.  The software
 * provided hereunder is on an "as is" basis, and dana and the
 * Zsh Development Group have no obligation to provide maintenance,
 * support, updates, enhancements, or modifications.
 */

#include "sleep.mdh"
#include "sleep.pro"

#include <math.h>
#include <stdint.h>
#include <time.h>

/**/
static int
bin_sleep(char *name, char **argv, UNUSED(Options ops), UNUSED(int func))
{
    const time_t max = sizeof(time_t) >= 8 ? INT64_MAX : INT32_MAX;

    char *arg;
    double sec = 0;
    struct timespec nsleep;

    while ((arg = *argv++)) {
	int err = 0;
	char unit, junk;
	mnumber mn;

	// for compatibility with other sleep implementations we support values
	// with units like 1d 12h. these aren't legal arithmetic expressions, so
	// we can simply scan for them. but we should let matheval() handle Inf
	// and NaN, in case it's actually a parameter name. also let it handle
	// '0x', since glibc sscanf() chokes on it (contra posix imo)
	if (strcasecmp(arg + (*arg == '-' || *arg == '+'), "0x") &&
		sscanf(arg, "%lf%c%c", &mn.u.d, &unit, &junk) == 2 &&
		!isinf(mn.u.d) && !isnan(mn.u.d)) {
	    switch (unit) {
		case 'd': mn.u.d *= 24; /* FALLTHROUGH */
		case 'h': mn.u.d *= 60; /* FALLTHROUGH */
		case 'm': mn.u.d *= 60; /* FALLTHROUGH */
		case 's': mn.type = MN_FLOAT; break;
		default:  err = 1;
	    }
	} else {
	    mn = matheval(arg);
	    if ((err = errflag & ERRFLAG_ERROR))
		errflag &= ~ERRFLAG_ERROR;
	}

	if (err || (mn.type == MN_FLOAT && isnan(mn.u.d))) {
	    zwarnnam(name, "invalid time interval: %s", arg);
	    return 1;
	}

	sec += mn.type == MN_FLOAT ? mn.u.d : (double) mn.u.l;
    }

    if (sec < 0 || isnan(sec)) {
	zwarnnam(name, "sum of time intervals must be a non-negative number");
	return 1;
    }

    if (sec >= max) {
	nsleep.tv_sec = max;
	nsleep.tv_nsec = 1e9 - 1;
    } else {
	double i, f;
	f = modf(sec, &i);
	nsleep.tv_sec = (time_t) i;
	nsleep.tv_nsec = (long) (f * 1e9);
    }

    return !!nanosleep(&nsleep, NULL);
}

static struct builtin bintab[] = {
    BUILTIN("sleep", 0, bin_sleep, 1, -1, 0, "", NULL),
};

static struct features module_features = {
    bintab, sizeof(bintab) / sizeof(*bintab),
    NULL, 0,
    NULL, 0,
    NULL, 0,
    0
};

/**/
int
setup_(UNUSED(Module m))
{
    return 0;
}

/**/
int
features_(Module m, char ***features)
{
    *features = featuresarray(m, &module_features);
    return 0;
}

/**/
int
enables_(Module m, int **enables)
{
    return handlefeatures(m, &module_features, enables);
}

/**/
int
boot_(UNUSED(Module m))
{
    return 0;
}

/**/
int
cleanup_(Module m)
{
    return setfeatureenables(m, &module_features, NULL);
}

/**/
int
finish_(UNUSED(Module m))
{
    return 0;
}
