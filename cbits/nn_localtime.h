/* A time of day in this machine's time zone. */
#ifndef NN_LOCALTIME_H
#define NN_LOCALTIME_H

#include <stdint.h>

/* The moment a date and a time of day name in the local time zone, in
 * seconds since the epoch, as mktime gives it when it is not told whether
 * daylight saving time is in effect: the month from 1, and a field that is
 * out of its range carried into the next.  Returns -1 when mktime has no
 * answer. */
int64_t nn_local_moment(int year, int month, int day, int hour, int minute,
                        int second);

#endif
