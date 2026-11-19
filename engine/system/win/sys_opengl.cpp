// SimpleGraphic Engine
// (c) David Gowor, 2014
//
// Module: System OpenGL
// Platform: Windows
//

#include "sys_local.h"

#define GLFW_EXPOSE_NATIVE_WIN32
#include <GLFW/glfw3.h>
#include <GLFW/glfw3native.h>
#include <EGL/egl.h>
#include <EGL/eglext.h>
#include <EGL/eglext_angle.h>

#include <glad/gles2.h>

// =====================
// sys_IOpenGL Interface
// =====================

class sys_openGL_c: public sys_IOpenGL {
public:
	// Interface
	bool	Init(sys_glSet_s* set);
	bool	Shutdown();
	void	CheckSwapchain() override;
	void	Swap();

	void*	GetProc(const char* name);

	// Encapsulated
	sys_openGL_c(sys_IMain* sysHnd);

	bool CreateWindowSurface();

	sys_main_c* sys;
	EGLDisplay eglDisplay{};
	EGLConfig eglConfig{};
	EGLSurface eglSurface{};
	EGLContext eglContext{};
	EGLint fbWidth{};
	EGLint fbHeight{};
};

sys_IOpenGL* sys_IOpenGL::GetHandle(sys_IMain* sysHnd)
{
	return new sys_openGL_c(sysHnd);
}

void sys_IOpenGL::FreeHandle(sys_IOpenGL* hnd)
{
	delete (sys_openGL_c*)hnd;
}

sys_openGL_c::sys_openGL_c(sys_IMain* sysHnd)
	: sys((sys_main_c*)sysHnd)
{
}

bool sys_openGL_c::CreateWindowSurface()
{
	auto* wnd = (GLFWwindow*)sys->video->GetWindowHandle();
	HWND hwnd = glfwGetWin32Window(wnd);

	const EGLint surfaceAttrs[]{EGL_NONE};
	eglSurface = eglCreateWindowSurface(
		eglDisplay,
		eglConfig,
		(EGLNativeWindowType)hwnd,
		surfaceAttrs
	);

	eglQuerySurface(eglDisplay, eglSurface, EGL_WIDTH, &fbWidth);
	eglQuerySurface(eglDisplay, eglSurface, EGL_WIDTH, &fbHeight);

	return eglSurface != EGL_NO_SURFACE;
}

// ===================
// System OpenGL Class
// ===================

bool sys_openGL_c::Init(sys_glSet_s* set)
{
	const EGLAttrib displayAttrs[]{
		EGL_PLATFORM_ANGLE_TYPE_ANGLE, EGL_PLATFORM_ANGLE_TYPE_D3D11_ANGLE,
		EGL_NONE,
	};

	eglDisplay = eglGetPlatformDisplay(
		EGL_PLATFORM_ANGLE_ANGLE,
		EGL_DEFAULT_DISPLAY,
		displayAttrs
	);
	if (!eglDisplay) {
		return true;
	}

	int major{}, minor{};
	if (!eglInitialize(eglDisplay, &major, &minor)) {
		return true;
	}

	const EGLint configAttrs[]{
		EGL_SURFACE_TYPE,		EGL_WINDOW_BIT,
		EGL_RENDERABLE_TYPE,	EGL_OPENGL_ES3_BIT,
		EGL_RED_SIZE,			8,
		EGL_GREEN_SIZE,			8,
		EGL_BLUE_SIZE,			8,
		EGL_ALPHA_SIZE,			8,
		EGL_DEPTH_SIZE,			0,
		EGL_STENCIL_SIZE,		0,
		EGL_NONE,
	};

	EGLint numConfigs{};

	if (!eglChooseConfig(eglDisplay, configAttrs, &eglConfig, 1, &numConfigs) || numConfigs == 0) {
		return true;
	}

	if (!CreateWindowSurface()) {
		return true;
	}

	const EGLint contextAttrs[]{
		EGL_CONTEXT_MAJOR_VERSION, 3,
		EGL_CONTEXT_MINOR_VERSION, 0,
		EGL_NONE,
	};

	eglContext = eglCreateContext(eglDisplay, eglConfig, EGL_NO_CONTEXT, contextAttrs);
	if (!eglContext) {
		return true;
	}

	if (!eglMakeCurrent(eglDisplay, eglSurface, eglSurface, eglContext)) {
		const EGLint error = eglGetError();
		return true;
	}

	gladLoadGLES2(eglGetProcAddress);

	// Set swap interval
	eglSwapInterval(eglDisplay, set->vsync ? 1 : 0);

	return false;
}

bool sys_openGL_c::Shutdown()
{
	if (eglSurface != EGL_NO_SURFACE) {
		eglDestroySurface(eglDisplay, eglSurface);
	}
	eglTerminate(eglDisplay);
	return false;
}

void sys_openGL_c::CheckSwapchain()
{
	int newWidth{}, newHeight{};
	glfwGetFramebufferSize((GLFWwindow*)sys->video->GetWindowHandle(), &newWidth, &newHeight);
	if (newWidth > 0 && newHeight > 0) {
		if (fbWidth != newWidth || fbHeight != newHeight) {
			eglMakeCurrent(eglDisplay, EGL_NO_SURFACE, EGL_NO_SURFACE, eglContext);
			if (eglSurface != EGL_NO_SURFACE) {
				eglDestroySurface(eglDisplay, eglSurface);
			}
			CreateWindowSurface();
			eglMakeCurrent(eglDisplay, eglSurface, eglSurface, eglContext);
		}
	}
}

void sys_openGL_c::Swap()
{
	eglSwapBuffers(eglDisplay, eglSurface);
}

void* sys_openGL_c::GetProc(const char* name)
{
	return (void*)eglGetProcAddress(name);
}
