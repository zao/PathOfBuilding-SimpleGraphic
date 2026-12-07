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

	struct UploadRegion
	{
		glm::ivec2 offset;
		glm::ivec2 extent;
		std::unique_ptr<std::byte[]> data;
	};

	struct StaticSource
	{
		std::filesystem::path fileName;
		// TODO(zao): figure out how to handle mipmaps and other load-time coercions, do we perform those at upload time or squirrel them away in here?
		std::unique_ptr<image_c> img;
	};

	struct RefreshableSource
	{
		// TODO(zao): maybe use an update region here instead so that there's not multiple types of formats/extents around?
		std::unique_ptr<image_c> img;
	};

	struct AugmentableSource
	{
		glm::ivec2 extent;
		std::vector<UploadRegion> uploadRegions;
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
	
	RuntimeSource source;

	GLenum target{};
	gli::format format{};
	gli::swizzles swizzles{};
	gli::extent2d extent{};
	size_t stackLayers = 1;
	size_t mipLevels = 1;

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

	void	PerformUpload();

private:
	class t_manager_c* manager;
	class r_renderer_c* renderer;
	void	Init(class r_ITexManager* manager, RuntimeSource&& source, int flags);
	void	Upload(int flags);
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
