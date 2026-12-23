import logging
import sys

from PyQt6 import QtCore, QtWidgets
from PyQt6.QtWebEngineCore import QWebEnginePage
from PyQt6.QtWebEngineWidgets import QWebEngineView

logger = logging.getLogger(__name__)


class FormHandlingWebPage(QWebEnginePage):
    """
    A web-page which signals for submitted Forms but does not change the URL.
    """

    formSubmitted = QtCore.pyqtSignal(QtCore.QUrl)

    def __init__(self):
        super().__init__()

    def acceptNavigationRequest(self, url, nav_type, is_main_frame):
        """Handle all submitted HTML-Forms by signalling, but don't
        change go to another URL
        """
        if nav_type == self.NavigationType.NavigationTypeFormSubmitted:
            # signal event
            self.formSubmitted.emit(url)
            return False
        else:
            return super().acceptNavigationRequest(url, nav_type, is_main_frame)


class BrowserWidget(QtWidgets.QWidget):
    """A simple browser widget to be used within tabs. Submitted Forms will be
    handled by the provided form handler `set_form_handler`.

    The content of the browser widget can be set using the set_html method.
    """

    def __init__(self):
        super().__init__()

        self.layout = QtWidgets.QHBoxLayout()
        self.setLayout(self.layout)

        self.webview = QWebEngineView()
        self.layout.addWidget(self.webview)

        self.set_form_handler(self._default_form_handler)

    def set_html(self, text: str):
        """set html string"""
        self.web_page = FormHandlingWebPage()
        self.webview.setPage(self.web_page)
        self.webview.page().formSubmitted.connect(self._handle_formSubmitted)
        self.webview.setHtml(text)

    @staticmethod
    def _default_form_handler(dict):
        for key, value in dict.items():
            print(str.format("{0} => {1}", key, value))

    def set_form_handler(self, handler):
        """the form handler should accept a dictionary with query results as input"""
        self.form_handler = handler

    def evaluate_javaScript(self, jscript):
        self.webview.page().runJavaScript(jscript)

    def _handle_formSubmitted(self, url):
        logger.debug("handleFromSubmitted:" + url.toString())
        items = QtCore.QUrlQuery(url).queryItems(
            QtCore.QUrl.ComponentFormattingOption.FullyDecoded
        )
        logger.debug("Query items: %s", dict(items))
        self.form_handler(dict(items))


if __name__ == "__main__":
    app = QtWidgets.QApplication(sys.argv)

    tab1 = BrowserWidget()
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
    tab1.set_html(html)
    tabs = QtWidgets.QTabWidget()
    tabs.addTab(tab1, "Test")
    tabs.resize(960, 1024)
    tabs.show()
    sys.exit(app.exec())
