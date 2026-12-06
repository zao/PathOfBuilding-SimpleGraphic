// SimpleGraphic Engine
// (c) David Gowor, 2014
//
// Render Texture Header
//

// =======
// Classes
// =======

#include <atomic>
#include <memory>
#include <string>
#include <variant>

class image_c;
class mip_set_c;

// Texture
class r_tex_c {
public:
	int		error;

	enum class TextureKind
	{
		Static,
		Refreshable,
		Augmentable,
	};

	struct StaticSource
	{
		std::filesystem::path fileName;
	};

	struct RefreshableSource
	{
		std::unique_ptr<image_c> img;
	};

	struct AugmentableSource
	{
		glm::ivec2 extent;
	};

	using RuntimeSource = std::variant<StaticSource, RefreshableSource, AugmentableSource>;

	enum Status
	{
		INIT,
		IN_QUEUE,
		PROCESSING,
		SIZE_KNOWN,
		PENDING_UPLOAD,
		DONE,
	};
	std::atomic<Status> status;
	std::atomic<int> loadPri;
	dword	texId;
	int		flags;
	std::string fileName;
	std::atomic<dword> fileWidth;
	std::atomic<dword> fileHeight;
	std::unique_ptr<image_c> img;
	GLenum target{};
	size_t stackLayers = 1;
	TextureKind kind{};
	uint32_t cpuSerial{};
	uint32_t gpuSerial{};

	r_tex_c(class r_ITexManager* manager, std::string_view fileName, int flags);
	r_tex_c(class r_ITexManager* manager, std::unique_ptr<image_c> newImg, int flags);
	r_tex_c(class r_ITexManager* manager, AugmentableSource source, int flags);
	~r_tex_c();

	void	Bind();
	void	Unbind();
	void	Enable();
	void	Disable();
	void	StartLoad();
	void	AbortLoad();
	void	ForceLoad();
	void	LoadFile();

	void	AppendRect(glm::ivec2 offset, glm::ivec2 size, std::unique_ptr<std::byte[]> data);

	static void PerformUpload(r_tex_c*);

private:
	class t_manager_c* manager;
	class r_renderer_c* renderer;
	void	Init(class r_ITexManager* manager, RuntimeSource&& source, int flags);
	void	Upload(image_c& img, int flags);
	std::unique_ptr<image_c> BuildMipSet(std::unique_ptr<image_c> img);
};

// ==========
// Interfaces
// ==========

// Texture Manager
class r_ITexManager {
public:
	static r_ITexManager* GetHandle(r_renderer_c* renderer);
	static void FreeHandle(r_ITexManager* hnd);

	virtual int		GetAsyncCount() = 0;
	virtual void	ProcessPendingTextureUploads() = 0;
};
