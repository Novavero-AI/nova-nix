#include "nn_localtime.h"

#include <string.h>
#include <time.h>

int64_t nn_local_moment(int year, int month, int day, int hour, int minute,
                        int second) {
  struct tm local;

  memset(&local, 0, sizeof local);
  local.tm_year = year - 1900;
  local.tm_mon = month - 1;
  local.tm_mday = day;
  local.tm_hour = hour;
  local.tm_min = minute;
  local.tm_sec = second;
  local.tm_isdst = -1;
  return (int64_t)mktime(&local);
}
