#ifndef _HELPERFUNCTIONS_h_
#define _HELPERFUNCTIONS_h_
#include <cstddef>
#include <vector>
#include <sstream>

#include "poi_3D_domain.h"

const int LG_NAME_SIZE = 32;
// a file name (LaGriT keeps up to 132 characters of one, token_full_lg)
const int LG_FILE_SIZE = 132;

double distance2D(Point x0, Point x1);
double distance2DSq(Point x0, Point x1);
double distance3D(Point x0, Point x1);
double distance3Dsq(Point x0, Point x1);

std::vector<std::string> splitOnWhiteSpace(std::string line);
void printPoint(Point point);
void process_lagrit_string(char mo_name[LG_NAME_SIZE], char mo_name_trim[LG_NAME_SIZE]);
void process_lagrit_string_n(const char *name, char *name_trim, std::size_t n);

#endif

