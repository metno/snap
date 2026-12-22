# SNAP: Servere Nuclear Accident Programme
# Copyright (C) 1992-2017   Norwegian Meteorological Institute
#
# This file is part of SNAP. SNAP is free software: you can
# redistribute it and/or modify it under the terms of the
# GNU General Public License as published by the
# Free Software Foundation, either version 3 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <https://www.gnu.org/licenses/>.
#
"""
********************* MainBrowserWindow ************************

A simpel Web Browser as interface-window using javascript callbacks
to get the information back to python

*******************************************************************
"""

import sys
from builtins import str

from PyQt6 import QtCore, QtGui, QtWebEngineWidgets, QtWidgets


class StartWebPage(QtWebEngineWidgets.QWebEnginePage):
    formSubmitted = QtCore.pyqtSignal(QtCore.QUrl)

    def __init__(self):
        super(StartWebPage, self).__init__()

    def acceptNavigationRequest(self, url, nav_type, is_main_frame):
        if nav_type == self.NavigationType.NavigationTypeFormSubmitted:
            # signal event
            self.formSubmitted.emit(url)
            return False
        else:
            return super().acceptNavigationRequest(url, nav_type, is_main_frame)


class MainBrowserWindow(QtWidgets.QMainWindow):
    def __init__(self):
        """
        Create main window with browser and a button
        """
        super(MainBrowserWindow, self).__init__()

        self.resize(960, 1024)
        self.centralwidget = QtWidgets.QWidget(self)

        self.mainLayout = QtWidgets.QHBoxLayout(self.centralwidget)
        self.frame = QtWidgets.QFrame(self.centralwidget)
        self.gridLayout = QtWidgets.QVBoxLayout(self.frame)
        self.horizontalLayout = QtWidgets.QHBoxLayout()
        self.tb_url = QtWidgets.QLineEdit(self.frame)
        self.bt_back = QtWidgets.QPushButton(self.frame)
        self.bt_ahead = QtWidgets.QPushButton(self.frame)
        self.bt_back.setIcon(QtGui.QIcon().fromTheme("go-previous"))
        self.bt_ahead.setIcon(QtGui.QIcon().fromTheme("go-next"))

        self.bt_back.setHidden(True)
        self.bt_ahead.setHidden(True)
        self.tb_url.setHidden(True)
        #         self.horizontalLayout.addWidget(self.bt_back)
        #         self.horizontalLayout.addWidget(self.bt_ahead)
        #         self.horizontalLayout.addWidget(self.tb_url)
        self.gridLayout.addLayout(self.horizontalLayout)

        self.webview = QtWebEngineWidgets.QWebView()
        self.gridLayout.addWidget(self.webview)
        self.mainLayout.addWidget(self.frame)
        self.setCentralWidget(self.centralwidget)

        self.tb_url.returnPressed.connect(self.browse)
        self.bt_back.clicked.connect(self.webview.back)
        self.bt_ahead.clicked.connect(self.webview.forward)
        self.webview.urlChanged.connect(self.url_changed)

        self.set_form_handler(self._default_form_handler)

        # self.default_url = "https://dokit.met.no/fou/kl/prosjekter/eemep/esnap_userdoc"
        # self.tb_url.setText(self.default_url)
        # self.browse()

    def browse(self):
        """browse an url"""
        url = self.tb_url.text() if self.tb_url.text() else self.default_url
        self.webview.setPage(QtWebEngineWidgets.QWebEnginePage())
        self.webview.load(QtCore.QUrl(url))
        self.webview.show()

    def url_changed(self, url):
        """Triggered when the url is changed"""
        self.tb_url.setText(url.toString())

    def set_html(self, text: str):
        """set html string"""
        self.tb_url.setText("")
        self.web_page = StartWebPage()
        self.webview.setPage(self.web_page)
        self.webview.page().urlChanged.connect(self._handle_formSubmitted)
        self.webview.setHtml(text)

    @staticmethod
    def _default_form_handler(dict: dict):
        for key, value in dict.items():
            print(str.format("{0} => {1}", key, value))

    def set_form_handler(self, handler):
        """the form handler should accept a dictionary with query results as input"""
        self.form_handler = handler

    def evaluate_javaScript(self, jscript):
        self.webview.page().runJavaScript(jscript)

    def _handle_formSubmitted(self, url):
        # I don't manage to get the right query strings from the web-page
        print("handleFromSubmitted:" + url.toString())
        query = QtCore.QUrlQuery(url)
        items = query.queryItems(QtCore.QUrl.ComponentFormattingOption.FullyDecoded)
        self.form_handler(dict(items))


if __name__ == "__main__":
    app = QtWidgets.QApplication(sys.argv)
    main = MainBrowserWindow()
    html = """
<html>
<body>
<form action="http://example.org" method="get">
Like it?
<input type="radio" name="like" value="yes"/> Yes
<input type="radio" name="like" value="no" /> No
<br/><input type="text" name="text" value="" />
<input type="submit" name="submit" value="Send"/>
</form>
</body>
</html>
"""
    main.set_html(html)
    main.show()
    sys.exit(app.exec_())
