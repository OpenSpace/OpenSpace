/*****************************************************************************************
 *                                                                                       *
 * OpenSpace                                                                             *
 *                                                                                       *
 * Copyright (c) 2014-2027                                                               *
 *                                                                                       *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of this  *
 * software and associated documentation files (the "Software"), to deal in the Software *
 * without restriction, including without limitation the rights to use, copy, modify,    *
 * merge, publish, distribute, sublicense, and/or sell copies of the Software, and to    *
 * permit persons to whom the Software is furnished to do so, subject to the following   *
 * conditions:                                                                           *
 *                                                                                       *
 * The above copyright notice and this permission notice shall be included in all copies *
 * or substantial portions of the Software.                                              *
 *                                                                                       *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED,   *
 * INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A         *
 * PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT    *
 * HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF  *
 * CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE  *
 * OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.                                         *
 ****************************************************************************************/

#ifndef __OPENSPACE_CORE___OVERLOADED___H__
#define __OPENSPACE_CORE___OVERLOADED___H__

#include <openspace/misc/dictionary.h>
#include <openspace/lua/lua_helper.h>

/**
 * Defines a helper struct that can be used in calls to std::visit to type-safe handle a
 * std::variant type
 *
 * Usage:
 *   std::visit(overloaded {
 *     [this](float value) { ... },
 *     [this](double value) { ... },
 *     [this](std::string value) { ... }
 *   }, item);
 */

template <class... Ts> struct overloaded : Ts... { using Ts::operator()...; };
template <class... Ts> overloaded(Ts...) -> overloaded<Ts...>;

/**
 * A lambda function that just returns the value as is; unchanged.
 */
template <typename T>
constexpr auto passthrough = [](T value) { return value; };

/**
 * A helper function to be used when either an identifier is passed directory, or a
 * dictionary is passed from which the identifier is stored in the `Identifier` key.
 */
inline std::string identifierFrom(const std::variant<std::string,
                                  openspace::Dictionary>& value)
{
    return std::visit(overloaded{
        passthrough<std::string>,
        [](const openspace::Dictionary& dictionary) -> std::string {
            if (!dictionary.hasValue<std::string>("Identifier")) {
                throw openspace::lua::LuaError("Table does not contain an Identifier");
            }
            return dictionary.value<std::string>("Identifier");
        }
    }, value);
}

#endif // __OPENSPACE_CORE___OVERLOADED___H__
