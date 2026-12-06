// SimpleGraphic Engine
// (c) David Gowor, 2014
//
// Module: Render Font
//

#include "r_local.h"

#include <cmath>
#include <flat_map>
#include <fstream>
#include <iostream>
#include <map>
#include <mdspan>
#include <ranges>
#include <string>
#include <tuple>

#include <absl/container/btree_map.h>
#include <absl/container/inlined_vector.h>
#include <cmrc/cmrc.hpp>
#include <fmt/format.h>

#define STB_TRUETYPE_IMPLEMENTATION
#include "stb_truetype.h"

CMRC_DECLARE(SimpleGraphic);

// =======
// Classes
// =======

// Glyph parameters
struct f_glyph_s {
	float	tcLeft = 0.0;
	float	tcRight = 0.0;
	float	tcTop = 0.0;
	float	tcBottom = 0.0;
	int		width = 0;
	int		spLeft = 0;
	int		spRight = 0;
	int		spTop = 0;
	uint32_t atlasId{};
	uint32_t atlasSlot{};
};

struct f_atlasSlot_s {
	glm::ivec2 offset;
	glm::ivec2 size;
};

struct f_atlas_s {
	/* Packing approach:
	* Rects in the atlas are packed line-wise below the most descending entry on the line above.
	*/

	r_tex_c* tex{};
	glm::ivec2 extent{};
	glm::ivec2 frontierOffset{};
	int tallestOnLine{};
	std::vector<f_atlasSlot_s> slots;

	std::optional<uint32_t> AllocateRect(glm::ivec2 size, int padding);
};

// Font height info
struct f_fontHeight_s {
	r_tex_c* tex{};
	f_atlas_s atlas;
	int		height{};
	int		baseline{};
	int		numGlyph{};
	absl::btree_map<char32_t, f_glyph_s> glyphs;
	f_glyph_s defGlyph{};
	std::vector<char> ttfData;
	stbtt_fontinfo ttfInfo{};

	std::optional<f_glyph_s> Glyph(char32_t ch) const {
		if (auto I = glyphs.find(ch); I != glyphs.end()) {
			return I->second;
		}
		return std::nullopt;
	}

	f_glyph_s GlyphOrDefault(char32_t ch) const {
		return Glyph(ch).value_or(defGlyph);
	}

	bool CoversGlyph(char32_t ch) const {
		return stbtt_FindGlyphIndex(&ttfInfo, ch);
	}

	std::optional<f_glyph_s> LoadGlyph(char32_t ch) {
		if (auto I = glyphs.find(ch); I != glyphs.end()) {
			return I->second;
		}
		if (!CoversGlyph(ch)) {
			return std::nullopt;
		}

		int w{}, h{}, xoff{}, yoff{};
		std::shared_ptr<unsigned char> bitmap{
			stbtt_GetCodepointBitmap(&ttfInfo, 0, stbtt_ScaleForPixelHeight(&ttfInfo, 1.2 * height), (int)(unsigned)ch, &w, &h, &xoff, &yoff),
			std::bind(stbtt_FreeBitmap, std::placeholders::_1, nullptr)
		};
		glm::ivec2 extent{w, h};
		const auto newSlot = atlas.AllocateRect(extent, 1);
		const auto atlasRect = atlas.slots[*newSlot];
		const auto dataLength = glm::compMul(atlasRect.size) * 4;
		auto bogusData = std::make_unique<std::byte[]>(dataLength);
		auto* p = bogusData.get();
		for (auto val : std::span(bitmap.get(), w* h)) {
			p[0] = p[1] = p[2] = (std::byte)0xFFu;
			p[3] = (std::byte)val;
			p += 4;
		}

		// TODO(zao): store or use better font metrics
		atlas.tex->AppendRect(atlasRect.offset, atlasRect.size, std::move(bogusData));
		return glyphs.emplace(ch, f_glyph_s{
			.width = extent.x,
			.spLeft = xoff,
			.spRight = 1,
			.spTop = baseline + yoff,
			.atlasId = 0,
			.atlasSlot = newSlot.value(), // TODO(zao): handle exhaustion
		}).first->second;
	}
};

// ===========
// Font Loader
// ===========

r_font_c::r_font_c(r_renderer_c* renderer, const char* fontName)
	: renderer(renderer)
{
	numFontHeight = 0;
	fontHeightMap = NULL;

	std::string fileNameBase = fmt::format(CFG_DATAPATH "Fonts/{}", fontName);

	// Open info file
	std::string tgfName = fileNameBase + ".tgf";
	std::ifstream tgf(tgfName);
	if (!tgf) {
		renderer->sys->con->Warning("font \"%s\" not found", fontName);
		return;
	}

	maxHeight = 0;
	f_fontHeight_s* fh = NULL;
	std::unique_ptr<image_c> tempAtlasSource;

	// Parse info file
	std::string sub;
	while (std::getline(tgf, sub)) {
		int h, x, y, w, sl, sr;
		if (sscanf(sub.c_str(), "HEIGHT %u;", &h) == 1) {
			// New height
			fh = new f_fontHeight_s;
			fontHeights[numFontHeight++] = fh;
			std::string tgaName = fmt::format("{}.{}.tga", fileNameBase, h);
			fh->tex = new r_tex_c(renderer->texMan, tgaName.c_str(), TF_NOMIPMAP);
			std::filesystem::path tgaPath = std::filesystem::u8path(tgaName);
			tempAtlasSource.reset(image_c::LoaderForFile(renderer->sys->con, tgaPath));
			tempAtlasSource->Load(tgaPath);

			glm::ivec2 srcExtent{fh->tex->fileWidth.load(), fh->tex->fileHeight.load()};

			// TODO(zao): specify font stack for each logical font ID elsewhere
			std::string ttfPath = fileNameBase.contains("Bold") ? "assets/fonts/Noto/NotoSans-Bold.ttf" : "assets/fonts/Noto/NotoSans-Regular.ttf";
			fh->ttfData.assign_range(cmrc::SimpleGraphic::get_filesystem().open(std::move(ttfPath)));
			stbtt_InitFont(&fh->ttfInfo, (const uint8_t*)fh->ttfData.data(), stbtt_GetFontOffsetForIndex((const uint8_t*)fh->ttfData.data(), 0));

			fh->atlas = f_atlas_s{
				.tex = new r_tex_c(renderer->texMan, r_tex_c::AugmentableSource{srcExtent}, TF_NOMIPMAP),
				.extent = {fh->tex->fileWidth.load(), fh->tex->fileHeight.load()},
			};
			fh->height = h;
			fh->baseline = 4 * h / 5; // TODO(zao): compute this better or measure and store it in the raster files
			if (h > maxHeight) {
				maxHeight = h;
			}
			fh->numGlyph = 0;
		}
		else if (fh && sscanf(sub.c_str(), "GLYPH %u %u %u %d %d;", &x, &y, &w, &sl, &sr) == 5) {
			// Add glyph
			if (fh->numGlyph >= 128) continue;
			f_glyph_s* glyph = &fh->glyphs[fh->numGlyph++];
			glyph->tcLeft = (float)x / fh->tex->fileWidth;
			glyph->tcRight = (float)(x + w) / fh->tex->fileWidth;
			glyph->tcTop = (float)y / fh->tex->fileHeight;
			glyph->tcBottom = (float)(y + fh->height) / fh->tex->fileHeight;
			glyph->width = w;
			glyph->spLeft = sl;
			glyph->spRight = sr;
			glyph->spTop = 0;

			auto slot = fh->atlas.AllocateRect({w, h}, 1);
			glyph->atlasId = 0;
			glyph->atlasSlot = *slot;

			auto atlasRect = fh->atlas.slots[*slot];
			const size_t dataLength = glm::compMul(atlasRect.size) * 4;
			std::unique_ptr<std::byte[]> glyphData = std::make_unique<std::byte[]>(dataLength);
			const auto srcStride = fh->tex->fileWidth * 4;
			const auto srcData = std::mdspan((const std::byte*)tempAtlasSource->tex.data(), fh->tex->fileHeight.load(), fh->tex->fileWidth.load(), 4u);
			const auto dstData = std::mdspan(glyphData.get(), (unsigned)atlasRect.size.y, (unsigned)atlasRect.size.x, 4u);

			for (unsigned row = 0; row < fh->height; ++row) {
				std::copy_n(&srcData[y + row, x, 0], w * 4, &dstData[row, 0, 0]);
			}

			fh->atlas.tex->AppendRect(atlasRect.offset, atlasRect.size, std::move(glyphData));
		}
	}

	// Generate mapping of text height to font height
	fontHeightMap = new int[maxHeight + 1];
	memset(fontHeightMap, 0, sizeof(int) * (maxHeight + 1));
	for (int i = 0; i < numFontHeight; i++) {
		int gh = fontHeights[i]->height;
		for (int h = gh; h <= maxHeight; h++) {
			fontHeightMap[h] = i;
		}
		if (i > 0) {
			int belowH = fontHeights[i - 1]->height;
			int lim = (gh - belowH - 1) / 2;
			for (int b = 0; b < lim; b++) {
				fontHeightMap[gh - b - 1] = i;
			}
		}
	}
}

r_font_c::~r_font_c()
{
	// Delete textures
	for (int i = 0; i < numFontHeight; i++) {
		delete fontHeights[i]->tex;
		delete fontHeights[i];
	}
	delete fontHeightMap;
}

// =============
// Font Renderer
// =============

std::u32string BuildTofuString(char32_t cp) {
	// Format unhandled Unicode codepoints like U+0123, higher planes have wider numbers.
	fmt::memory_buffer buf;
	fmt::format_to(fmt::appender(buf), "[U+{:04X}]", (uint32_t)cp);
	std::u32string ret;
	ret.reserve(buf.size());
	std::copy(buf.begin(), buf.end(), std::back_inserter(ret));
	return ret;
}

int const tofuSizeReduction = 3;

int r_font_c::StringWidthInternal(f_fontHeight_s* fh, std::u32string_view str, int height, float scale)
{
	int heightIdx = (int)(std::find(fontHeights, fontHeights + numFontHeight, fh) - fontHeights);
	auto tofuFont = FindSmallerFontHeight(height, heightIdx, tofuSizeReduction);

	auto measureCodepoint = [](f_fontHeight_s* glyphFh, char32_t cp) {
		auto glyph = glyphFh->Glyph(cp).or_else(std::bind(&f_fontHeight_s::LoadGlyph, glyphFh, cp)).value_or(glyphFh->defGlyph);
		return glyph.width + glyph.spLeft + glyph.spRight;
	};

	float width = 0.0f;
	for (size_t idx = 0; idx < str.size();) {
		auto ch = str[idx];
		int escLen = IsColorEscape(str.substr(idx));
		if (escLen) {
			idx += escLen;
		}
		else if (!fh->CoversGlyph(ch)) {
			auto tofu = BuildTofuString(ch);
			for (auto cp : tofu) {
				width += measureCodepoint(tofuFont.fh, cp);
				width = std::ceil(width);
			}
			++idx;
		}
		else if (ch == U'\t') {
			const auto& glyph = fh->GlyphOrDefault(U' ');
			int spWidth = glyph.width + glyph.spLeft + glyph.spRight;
			width += spWidth * 4 * scale;
			width = std::ceil(width);
			++idx;
		}
		else {
			width += measureCodepoint(fh, ch) * scale;
			width = std::ceil(width);
			++idx;
		}
	}
	return static_cast<int>(width);
}

int r_font_c::StringWidth(int height, std::u32string_view str)
{
	auto mainFont = FindFontHeight(height);
	f_fontHeight_s* fh = mainFont.fh;
	int max = 0;
	float const scale = (float)height / fh->height;
	for (auto I = str.begin(); I != str.end(); ++I) {
		auto lineEnd = std::find(I, str.end(), U'\n');
		if (I != lineEnd) {
			std::u32string_view line(&*I, std::distance(I, lineEnd));
			int lw = StringWidthInternal(fh, line, height, scale);
			max = (std::max)(max, lw);
		}
		if (lineEnd == str.end()) {
			break;
		}
		I = lineEnd;
	}
	return max;
}

size_t r_font_c::StringCursorInternal(f_fontHeight_s* fh, std::u32string_view str, int height, float scale, int curX)
{
	int heightIdx = (int)(std::find(fontHeights, fontHeights + numFontHeight, fh) - fontHeights);
	auto tofuFont = FindSmallerFontHeight(height, heightIdx, tofuSizeReduction);

	auto measureCodepoint = [](f_fontHeight_s* glyphFh, char32_t cp) {
		auto glyph = glyphFh->Glyph(cp).or_else(std::bind(&f_fontHeight_s::LoadGlyph, glyphFh, cp)).value_or(glyphFh->defGlyph);
		return glyph.width + glyph.spLeft + glyph.spRight;
	};

	float x = 0.0f;
	auto I = str.begin();
	auto lineEnd = std::find(I, str.end(), U'\n');
	while (I != lineEnd) {
		auto tail = str.substr(std::distance(str.begin(), I));
		int escLen = IsColorEscape(tail);
		if (escLen) {
			I += escLen;
		}
		else if (!fh->CoversGlyph(*I)) {
			auto tofu = BuildTofuString(*I);
			for (auto cp : tofu) {
				x += measureCodepoint(tofuFont.fh, cp);
				x = std::ceil(x);
				if (curX <= x) {
					return std::distance(str.begin(), I);
				}
			}
			++I;
		}
		else if (*I == U'\t') {
			const auto& glyph = fh->GlyphOrDefault(U' ');
			float fullWidth = (glyph.width + glyph.spLeft + glyph.spRight) * 4.0f * scale;
			float halfWidth = std::ceil(fullWidth / 2.0f);
			x += halfWidth;
			x = std::ceil(x);
			if (curX <= x) {
				break;
			}
			x += fullWidth - halfWidth;
			x = std::ceil(x);
			if (curX <= x) {
				break;
			}
			++I;
		}
		else {
			x += measureCodepoint(fh, *I) * scale;
			x = std::ceil(x);
			if (curX <= x) {
				break;
			}
			++I;
		}
	}
	return std::distance(str.begin(), I);
}

int	r_font_c::StringCursorIndex(int height, std::u32string_view str, int curX, int curY)
{
	auto mainFont = FindFontHeight(height);
	f_fontHeight_s* fh = mainFont.fh;
	int lastIndex = 0;
	int lineY = height;
	float scale = (float)height / fh->height;

	auto I = str.begin();
	while (I != str.end()) {
		auto lineEnd = std::find(I, str.end(), U'\n');
		auto line = str.substr(std::distance(str.begin(), I), std::distance(I, lineEnd));
		lastIndex = (int)(StringCursorInternal(fh, line, height, scale, curX));
		if (curY <= lineY) {
			break;
		}
		if (lineEnd == str.end()) {
			break;
		}
		I = lineEnd + 1;
		lineY += height;
	}
	return (int)std::distance(str.begin(), I) + lastIndex;
}

r_font_c::EmbeddedFontSpec r_font_c::FindSmallerFontHeight(int height, int heightIdx, int sizeReduction) {
	EmbeddedFontSpec ret{};
	ret.fh = fontHeights[heightIdx];
	ret.yPad = 0;
	for (int tofuIdx = heightIdx - 1; tofuIdx >= 0; --tofuIdx) {
		auto candFh = fontHeights[tofuIdx];
		int heightDiff = height - candFh->height;
		if (heightDiff >= sizeReduction) {
			ret.fh = candFh;
			ret.yPad = (int)std::ceil(heightDiff / 2.0f);
			break;
		}
	}
	return ret;
}

r_font_c::FontHeightEntry r_font_c::FindFontHeight(int height) {
	FontHeightEntry ret{};
	if (height > maxHeight) {
		// Too large heights get the largest font size.
		ret.heightIdx = numFontHeight - 1;
	}
	else if (height < 0) {
		// Negative heights get the smallest font size.
		ret.heightIdx = 0;
	}
	else {
		ret.heightIdx = fontHeightMap[height];
	}
	ret.fh = fontHeights[ret.heightIdx];
	return ret;
}

void r_font_c::DrawTextLine(scp_t pos, int align, int height, col4_t col, std::u32string_view str)
{
	// Check if the line is visible
	if (pos[Y] >= renderer->sys->video->vid.size[1] || pos[Y] <= -height) {
		// Just process the colour codes
		while (!str.empty()) {
			// Check for escape character
			int escLen = IsColorEscape(str);
			if (escLen) {
				str = ReadColorEscape(str, col);
				col[3] = 1.0f;
				renderer->curLayer->Color(col);
				continue;
			}
			str = str.substr(1);
		}
		return;
	}

	// Find best height to use
	auto mainFont = FindFontHeight(height);
	f_fontHeight_s* fh = mainFont.fh;
	float scale = (float)height / fh->height;
	auto tofuFont = FindSmallerFontHeight(height, mainFont.heightIdx, tofuSizeReduction);

	// Calculate the string position
	float x = pos[X];
	float y = std::floor(pos[Y]);
	if (align != F_LEFT) {
		// Calculate the real width of the string
		float width = StringWidthInternal(fh, str, height, scale);
		switch (align) {
		case F_CENTRE:
			x = floor((renderer->VirtualScreenWidth() - width) / 2.0f + pos[X]);
			break;
		case F_RIGHT:
			x = floor(renderer->VirtualScreenWidth() - width - pos[X]);
			break;
		case F_CENTRE_X:
			x = floor(pos[X] - width / 2.0f);
			break;
		case F_RIGHT_X:
			x = floor(pos[X] - width);
			break;
		}
	}

	// Snap the starting x position to the pixel grid so the leading glyph isn't blurred.
	x = std::round(x);
	
	struct QuadSpan
	{
		r_tex_c* tex{};
		glm::vec4 color{};

		using Key = std::pair<r_tex_c*, std::array<float, 4>>;

		Key SortKey() const noexcept { return {tex,{color.r, color.g, color.b, color.a}}; }

		std::vector<glm::vec2> xys;
		std::vector<glm::vec2> uvs;
	};

	absl::InlinedVector<QuadSpan, 4> quadSpans;
	auto curQuadSpan = quadSpans.end();

	auto drawCodepoint = [this, &quadSpans, &curQuadSpan, &col, &x, y](f_fontHeight_s* fh, int height, float scale, int yShift, char32_t cp) {
		auto glyph = fh->Glyph(cp).or_else(std::bind(&f_fontHeight_s::LoadGlyph, fh, cp));
		if (!glyph) {
			return;
		}
		const float cpY = y + yShift + glyph->spTop;
		x += glyph->spLeft * scale;
		if (glyph->width) {
			float w = glyph->width * scale;
			if (x + w >= 0 && x < renderer->VirtualScreenWidth()) {
				QuadSpan::Key key{fh->atlas.tex,{col[0], col[1], col[2], col[3]}};
				if (curQuadSpan == quadSpans.end() || curQuadSpan->SortKey() != key) {
					if (auto spanI = std::ranges::find(quadSpans, key, &QuadSpan::SortKey); spanI != quadSpans.end()) {
						curQuadSpan = spanI;
					}
					else {
						quadSpans.emplace_back(key.first, glm::make_vec4(col));
						curQuadSpan = std::prev(quadSpans.end());
					}
				}

				const auto atlasExtent = fh->atlas.extent;
				const auto& atlasEntry = fh->atlas.slots[glyph->atlasSlot];
				const auto tcOffset = atlasEntry.offset;
				const auto tcSize = atlasEntry.size;

				auto& xys = curQuadSpan->xys;
				xys.emplace_back(x, cpY);
				xys.emplace_back(x + w, cpY);
				xys.emplace_back(x + w, cpY + tcSize.y);
				xys.emplace_back(x, cpY + tcSize.y);

				const auto tcLeft = (float)tcOffset.x / atlasExtent.x;
				const auto tcRight = (float)(tcOffset.x + tcSize.x) / atlasExtent.x;
				const auto tcTop = (float)tcOffset.y / atlasExtent.y;
				const auto tcBottom = (float)(tcOffset.y + tcSize.y) / atlasExtent.y;
				
				auto& uvs = curQuadSpan->uvs;
				uvs.emplace_back(tcLeft, tcTop);
				uvs.emplace_back(tcRight, tcTop);
				uvs.emplace_back(tcRight, tcBottom);
				uvs.emplace_back(tcLeft, tcBottom);
			}
			x += w;
		}
		x += glyph->spRight * scale;
		x = std::ceil(x);
	};

	// Render the string
	for (auto tail = str; !tail.empty();) {
		// Draw unprintable characters as tofu placeholders
		auto ch = tail[0];
		if (!fh->CoversGlyph(ch)) {
			auto tofu = BuildTofuString(ch);
			for (auto ch : tofu) {
				drawCodepoint(tofuFont.fh, tofuFont.fh->height, 1.0f, tofuFont.yPad, ch);
			}
			tail = tail.substr(1);
			continue;
		}

		// Check for escape character
		int escLen = IsColorEscape(tail);
		if (escLen) {
			tail = ReadColorEscape(tail, col);
			col[3] = 1.0f;
			continue;
		}

		// Handle tabs
		if (ch == U'\t') {
			const auto& glyph = fh->GlyphOrDefault(U' ');
			int spWidth = glyph.width + glyph.spLeft + glyph.spRight;
			x+= (spWidth << 2) * scale;
			tail = tail.substr(1);
			continue;
		}

		// Draw glyph
		drawCodepoint(fh, height, scale, 0, ch);
		tail = tail.substr(1);
	}

	std::ranges::stable_sort(quadSpans, std::less<>{}, &QuadSpan::SortKey);
	std::optional<glm::vec4> lastColor;
	for (auto& span : quadSpans) {
		renderer->curLayer->Bind(span.tex);
		if (lastColor != span.color) {
			renderer->curLayer->Color(glm::value_ptr(span.color));
			lastColor = span.color;
		}
		renderer->curLayer->Quads(span.xys, span.uvs);
	}
	if (lastColor != glm::make_vec4(col)) {
		renderer->curLayer->Color(col);
	}
}

void r_font_c::Draw(scp_t pos, int align, int height, col4_t col, std::u32string_view str)
{
	if (str.empty()) {
		pos[Y]+= height;
		return;
	}

	// Prepare for rendering
	renderer->curLayer->Color(col);

	// Separate into lines and render them
	for (auto I = str.begin(); I != str.end(); ++I) {
		auto lineEnd = std::find(I, str.end(), U'\n');
		if (I != lineEnd) {
			std::u32string_view line(&*I, std::distance(I, lineEnd));
			DrawTextLine(pos, align, height, col, line);
		}
		pos[Y] += height;
		if (lineEnd == str.end()) {
			break;
		}
		I = lineEnd;
	}
}

void r_font_c::FDraw(scp_t pos, int align, int height, col4_t col, const char* fmt, ...)
{
	va_list va;
	va_start(va, fmt);
	VDraw(pos, align, height, col, fmt, va);
	va_end(va);
}

void r_font_c::VDraw(scp_t pos, int align, int height, col4_t col, const char* fmt, va_list va)
{
	char str[65536];
	vsnprintf(str, 65535, fmt, va);
	str[65535] = 0;
	auto idxStr = IndexUTF8ToUTF32(str);
	Draw(pos, align, height, col, idxStr.text);
}

std::optional<uint32_t> f_atlas_s::AllocateRect(glm::ivec2 size, int padding)
{
	const glm::ivec2 paddedSize = size + glm::ivec2(2 * padding);
	if (glm::any(glm::greaterThan(paddedSize, extent))) {
		// Too large for the atlas.
		return std::nullopt;
	}

	if (frontierOffset.x + paddedSize.x > extent.x) {
		// Doesn't fit on current line, advance to next line.
		frontierOffset = {0, frontierOffset.y + tallestOnLine};
		tallestOnLine = 0;
	}

	if (frontierOffset.y + paddedSize.y > extent.y) {
		// Doesn't fit on final line.
		return std::nullopt;
	}

	slots.emplace_back(f_atlasSlot_s{
		.offset = frontierOffset + padding,
		.size = size,
	});

	// Advance bookkeeping.
	frontierOffset.x += paddedSize.x;
	if (tallestOnLine < paddedSize.y) {
		tallestOnLine = paddedSize.y;
	}

	return (uint32_t)(slots.size() - 1);
}
