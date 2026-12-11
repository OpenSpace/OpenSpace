/*****************************************************************************************
 *                                                                                       *
 * OpenSpace                                                                             *
 *                                                                                       *
 * Copyright (c) 2014-2026                                                               *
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

#ifndef __OPENSPACE_APP_ASSETBUILDER___DOCUMENTATION___H__
#define __OPENSPACE_APP_ASSETBUILDER___DOCUMENTATION___H__

#include <QString>

/**
 * A struct that is used to send information from schema members (e.g. "Identifier") and
 * classes (e.g. "Renderable") to the documentation right hand side panel.
 */
struct Documentation {
    /// Display name of the doc, e.g. "Identifier" or "RenderableAtmosphere"
    QString name;
    /// "Boolean", "String", "Double", "Table", etc.
    QString type;
    /// Optional flag
    bool isOptional = true;
    /// Short text underneath the title, e.g. "Value of type 'Double'"
    QString description;
    /// Full descriptive text (can contain Markdown)
    QString documentation;
};

#endif // __OPENSPACE_APP_ASSETBUILDER___DOCUMENTATION___H__
