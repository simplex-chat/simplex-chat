#include <QDir>
#include <QElapsedTimer>
#include <QFile>
#include <QGuiApplication>
#include <QImage>
#include <QKeyEvent>
#include <QNetworkAccessManager>
#include <QNetworkRequest>
#include <QQmlAbstractUrlInterceptor>
#include <QQmlContext>
#include <QQmlEngine>
#include <QQmlError>
#include <QQmlNetworkAccessManagerFactory>
#include <QQuickItem>
#include <QQuickView>
#include <QUrl>
#include <QWindow>

#include <atomic>
#include <condition_variable>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <mutex>
#include <thread>

#ifdef Q_OS_WIN
#define NOMINMAX
#include <windows.h>
#define SXQT_API extern "C" __declspec(dllexport)
#else
#include <dlfcn.h>
#define SXQT_API extern "C" __attribute__((visibility("default")))
#endif

typedef void (*sxqt_callback)(int event, const char *text);

#ifdef Q_OS_LINUX
static void keepXlibHandlers(bool beforeQt);
#endif

namespace sxqt {

enum Event { EventReady = 1, EventTabOut = 2, EventFocusRequest = 3, EventFailed = 4 };

sxqt_callback callback = nullptr;
std::atomic<bool> hostFocused{false};

void emitEvent(Event event, const QByteArray &text)
{
    if (callback)
        callback(event, text.constData());
}

class Bridge : public QObject
{
    Q_OBJECT
public:
    Q_INVOKABLE void tabOut(bool forward) { emitEvent(EventTabOut, forward ? "next" : "previous"); }
};

class HostWindow : public QWindow
{
public:
    HostWindow(WId id, QQuickWindow *content) : content(content)
    {
        setProperty("_q_foreignWinId", QVariant::fromValue(id));
        create();
    }

    WId foreignId() const { return property("_q_foreignWinId").value<WId>(); }

    QAccessibleInterface *accessibleRoot() const override { return content->accessibleRoot(); }

private:
    QQuickWindow *content;
};

class PressFilter : public QObject
{
protected:
    bool eventFilter(QObject *watched, QEvent *event) override
    {
        if (event->type() == QEvent::MouseButtonPress) {
#ifdef Q_OS_WIN
            if (hostFocused) {
                QWindow *window = static_cast<QWindow *>(watched);
                QMetaObject::invokeMethod(window, [window] { window->requestActivate(); }, Qt::QueuedConnection);
            }
#endif
            emitEvent(EventFocusRequest, "press");
        }
        return false;
    }
};

#ifdef Q_OS_WIN
constexpr Qt::CaseSensitivity pathCase = Qt::CaseInsensitive;
#else
constexpr Qt::CaseSensitivity pathCase = Qt::CaseSensitive;
#endif

bool ownUrl(const QUrl &url, const QString &root)
{
    if (url.scheme() == QStringLiteral("qrc"))
        return url.authority().isEmpty();
    return url.isLocalFile() && url.host().isEmpty() && QDir::cleanPath(url.toLocalFile()).startsWith(root, pathCase);
}

class LocalOnly : public QQmlAbstractUrlInterceptor
{
public:
    explicit LocalOnly(const QString &root) : root(root) {}

    QUrl intercept(const QUrl &url, DataType) override
    {
        if (ownUrl(url, root))
            return url;
        qWarning("sxqt: url refused: %s", qPrintable(url.toString()));
        return QUrl();
    }

private:
    QString root;
};

class OfflineAccessManager : public QNetworkAccessManager
{
public:
    OfflineAccessManager(const QString &root, QObject *parent) : QNetworkAccessManager(parent), root(root) {}

protected:
    QNetworkReply *createRequest(Operation op, const QNetworkRequest &request, QIODevice *data) override
    {
        if (ownUrl(request.url(), root))
            return QNetworkAccessManager::createRequest(op, request, data);
        qWarning("sxqt: network request refused: %s", qPrintable(request.url().toString()));
        return QNetworkAccessManager::createRequest(op, QNetworkRequest(QUrl(QStringLiteral("refused:"))), data);
    }

private:
    QString root;
};

class OfflineNetwork : public QQmlNetworkAccessManagerFactory
{
public:
    explicit OfflineNetwork(const QString &root) : root(root) {}

    QNetworkAccessManager *create(QObject *parent) override { return new OfflineAccessManager(root, parent); }

private:
    QString root;
};

QByteArray inputModules()
{
    const QByteArray xim = qgetenv("XMODIFIERS");
    const QByteArray gtk = qgetenv("GTK_IM_MODULE");
    if (xim.contains("@im=fcitx") || gtk.startsWith("fcitx"))
        return "fcitx;compose";
    if (xim.contains("@im=ibus") || gtk == "ibus")
        return "ibus;compose";
    return "compose";
}

struct Embed
{
    QQuickView *view = nullptr;
    QQuickItem *root = nullptr;
    HostWindow *host = nullptr;
    QElapsedTimer sinceAttach;
    bool framed = false;
    bool failed = false;
    QWindow parking;
};

Embed *embed = nullptr;
std::mutex startMutex;
std::condition_variable startCondition;
bool startRequested = false;
bool startDone = false;
int startResult = -1;

void resizeView(Embed &e, int width, int height, double scale)
{
    if (width <= 0 || height <= 0)
        return;
    const qreal ratio = e.view->devicePixelRatio();
    e.view->setGeometry(0, 0, qRound(width * scale / ratio), qRound(height * scale / ratio));
}

void detach(Embed &e)
{
    if (!e.host)
        return;
    e.view->hide();
    e.view->setParent(&e.parking);
    delete e.host;
    e.host = nullptr;
}

void attach(Embed &e, WId parent, int width, int height, double scale)
{
    if (e.failed)
        return;
    if (!e.host || e.host->foreignId() != parent) {
        detach(e);
        e.host = new HostWindow(parent, e.view);
        e.view->setParent(e.host);
    }
    e.framed = false;
    e.sinceAttach.start();
    resizeView(e, width, height, scale);
    e.view->show();
    resizeView(e, width, height, scale);
#ifdef Q_OS_WIN
    HWND hwnd = reinterpret_cast<HWND>(parent);
    SetWindowLongPtrW(hwnd, GWL_STYLE, GetWindowLongPtrW(hwnd, GWL_STYLE) | WS_CLIPCHILDREN);
#endif
}

void focusEdge(Embed &e, int edge)
{
    e.view->requestActivate();
    QMetaObject::invokeMethod(e.root, "focusEdge", Q_ARG(QVariant, QVariant(edge)));
}

uint8_t *grab(Embed &e, int *width, int *height)
{
    if (!e.host)
        return nullptr;
    const QImage image = e.view->grabWindow().convertToFormat(QImage::Format_ARGB32);
    if (image.isNull())
        return nullptr;
    const qsizetype rowBytes = qsizetype(image.width()) * 4;
    uint8_t *pixels = static_cast<uint8_t *>(std::malloc(rowBytes * image.height()));
    if (!pixels)
        return nullptr;
    for (int y = 0; y < image.height(); ++y)
        std::memcpy(pixels + y * rowBytes, image.constScanLine(y), rowBytes);
    *width = image.width();
    *height = image.height();
    return pixels;
}

void key(Embed &e, int qtKey, int modifiers, const QString &text)
{
    const Qt::KeyboardModifiers mods = Qt::KeyboardModifiers::fromInt(modifiers);
    QKeyEvent press(QEvent::KeyPress, qtKey, mods, text);
    QCoreApplication::sendEvent(e.view, &press);
    QKeyEvent release(QEvent::KeyRelease, qtKey, mods, text);
    QCoreApplication::sendEvent(e.view, &release);
    e.view->requestActivate();
}

void runQt(QString dir, double scale)
{
#ifdef Q_OS_LINUX
    if (!dlopen(QFile::encodeName(dir + QStringLiteral("/plugins/platforms/libqxcb.so")).constData(), RTLD_NOW)) {
        qWarning("sxqt: %s", dlerror());
        std::lock_guard<std::mutex> lock(startMutex);
        startResult = 2;
        startDone = true;
        startCondition.notify_all();
        return;
    }
    qputenv("QT_QPA_PLATFORM", "xcb");
    qputenv("QT_ENABLE_HIGHDPI_SCALING", "0");
    qputenv("QT_SCALE_FACTOR", QByteArray::number(scale));
    qputenv("QT_FONT_DPI", "96");
    if (!qEnvironmentVariableIsSet("QT_IM_MODULE") && !qEnvironmentVariableIsSet("QT_IM_MODULES"))
        qputenv("QT_IM_MODULES", inputModules());
#endif
    qputenv("QT_PLUGIN_PATH", QFile::encodeName(dir + QStringLiteral("/plugins")));
    qputenv("QML_IMPORT_PATH", QFile::encodeName(dir + QStringLiteral("/qml")));

    static int argc = 1;
    static char name[] = "simplex";
    static char *argv[] = {name, nullptr};
#ifdef Q_OS_LINUX
    keepXlibHandlers(true);
#endif
    QGuiApplication app(argc, argv);
#ifdef Q_OS_LINUX
    keepXlibHandlers(false);
#endif
    app.setApplicationName(QStringLiteral("SimpleX"));
    app.setQuitOnLastWindowClosed(false);

    Embed e;
    const QString root = QDir::cleanPath(dir) + QLatin1Char('/');
    LocalOnly urls(root);
    OfflineNetwork network(root);
    QQuickView view;
    view.setTitle(QStringLiteral("Chats"));
    view.setResizeMode(QQuickView::SizeRootObjectToView);
    view.setColor(Qt::white);
    Bridge bridge;
    view.engine()->addUrlInterceptor(&urls);
    view.engine()->setNetworkAccessManagerFactory(&network);
    view.rootContext()->setContextProperty(QStringLiteral("bridge"), &bridge);
    view.rootContext()->setContextProperty(QStringLiteral("uiZoom"), 1.0);
    view.rootContext()->setContextProperty(QStringLiteral("uiFontScale"), 1.0);
    view.setSource(QUrl::fromLocalFile(dir + QStringLiteral("/main.qml")));
    for (const QQmlError &error : view.errors())
        qWarning("sxqt: %s", qPrintable(error.toString()));
    e.view = &view;
    e.root = view.rootObject();

    PressFilter filter;
    view.installEventFilter(&filter);
    QObject::connect(&view, &QQuickWindow::frameSwapped, &view, [&e] {
        if (!e.framed) {
            e.framed = true;
            emitEvent(EventReady, QByteArray::number(e.sinceAttach.elapsed()));
        }
    });
    QObject::connect(&view, &QQuickWindow::sceneGraphError, &view, [&e](QQuickWindow::SceneGraphError, const QString &message) {
        qWarning("sxqt: %s", qPrintable(message));
        e.failed = true;
        QMetaObject::invokeMethod(e.view, [&e] { detach(e); }, Qt::QueuedConnection);
        emitEvent(EventFailed, message.toUtf8());
    });
    {
        std::lock_guard<std::mutex> lock(startMutex);
        embed = &e;
        startResult = e.root ? 0 : 1;
        startDone = true;
    }
    startCondition.notify_all();
    app.exec();
}

template <typename F>
void onQt(F f, Qt::ConnectionType type = Qt::QueuedConnection)
{
    if (embed && embed->root)
        QMetaObject::invokeMethod(qApp, std::move(f), type);
}

} // namespace sxqt

using namespace sxqt;

SXQT_API int sxqt_start(const char *qtDir, double scale, sxqt_callback cb)
{
    std::unique_lock<std::mutex> lock(startMutex);
    if (!startRequested) {
        startRequested = true;
        callback = cb;
        std::thread(runQt, QString::fromUtf8(qtDir), scale).detach();
    }
    startCondition.wait(lock, [] { return startDone; });
    return startResult;
}

SXQT_API void sxqt_attach(int64_t parent, int width, int height, double scale)
{
    onQt([=] { attach(*embed, WId(parent), width, height, scale); });
}

SXQT_API void sxqt_resize(int width, int height, double scale)
{
    onQt([=] {
        if (embed->host)
            resizeView(*embed, width, height, scale);
    });
}

SXQT_API void sxqt_focus(int edge)
{
    onQt([=] { focusEdge(*embed, edge); });
}

SXQT_API void sxqt_host_focus(int focused)
{
    hostFocused = focused != 0;
}

SXQT_API void sxqt_detach()
{
    onQt([] { detach(*embed); }, Qt::BlockingQueuedConnection);
}

SXQT_API void sxqt_set_zoom(double zoom, double fontScale)
{
    onQt([=] {
        embed->view->rootContext()->setContextProperty(QStringLiteral("uiZoom"), zoom);
        embed->view->rootContext()->setContextProperty(QStringLiteral("uiFontScale"), fontScale);
    });
}

SXQT_API uint8_t *sxqt_grab(int *width, int *height)
{
    uint8_t *pixels = nullptr;
    onQt([&] { pixels = grab(*embed, width, height); }, Qt::BlockingQueuedConnection);
    return pixels;
}

SXQT_API void sxqt_free(void *pixels)
{
    std::free(pixels);
}

SXQT_API void sxqt_key(int qtKey, int modifiers, const char *text)
{
    const QString value = QString::fromUtf8(text);
    onQt([=] { key(*embed, qtKey, modifiers, value); });
}

#include "sxqt.moc"

#ifdef Q_OS_LINUX
#include <X11/Xlib.h>

static XErrorHandler awtErrorHandler = nullptr;
static XIOErrorHandler awtIOErrorHandler = nullptr;

static void keepXlibHandlers(bool beforeQt)
{
    if (beforeQt) {
        awtErrorHandler = XSetErrorHandler(nullptr);
        XSetErrorHandler(awtErrorHandler);
        awtIOErrorHandler = XSetIOErrorHandler(nullptr);
        XSetIOErrorHandler(awtIOErrorHandler);
        return;
    }
    XSetErrorHandler(awtErrorHandler);
    XSetIOErrorHandler(awtIOErrorHandler);
}
#endif
