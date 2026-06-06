import 'package:http/http.dart' as http;
import 'package:html/parser.dart' as html_parser;
import 'package:html/dom.dart';
import 'package:uuid/uuid.dart';
import '../models/article.dart';

class ArticleScraperService {
  static const _uuid = Uuid();

  Future<Article> scrapeUrl(String url) async {
    final response = await http.get(
      Uri.parse(url),
      headers: {'User-Agent': 'Mozilla/5.0 (compatible; ArticlePodcastBot/1.0)'},
    ).timeout(const Duration(seconds: 15));

    if (response.statusCode != 200) {
      throw Exception('Failed to fetch article: HTTP ${response.statusCode}');
    }

    final document = html_parser.parse(response.body);
    final title = _extractTitle(document);
    final content = _extractContent(document);
    final description = _extractMeta(document, 'description');
    final imageUrl = _extractOgImage(document);

    if (content.trim().isEmpty) {
      throw Exception('Could not extract article content from this URL. The site may block scraping.');
    }

    return Article(
      id: _uuid.v4(),
      title: title,
      url: url,
      content: content,
      description: description,
      imageUrl: imageUrl,
      source: Uri.parse(url).host,
      publishedAt: DateTime.now(),
    );
  }

  String _extractTitle(Document doc) {
    // Try Open Graph first, then article title, then page title
    final og = doc.querySelector('meta[property="og:title"]')?.attributes['content'];
    if (og != null && og.isNotEmpty) return og;

    final h1 = doc.querySelector('article h1')?.text;
    if (h1 != null && h1.isNotEmpty) return h1.trim();

    final title = doc.querySelector('title')?.text ?? 'Untitled Article';
    return title.trim();
  }

  String _extractContent(Document doc) {
    // Remove noise elements
    for (final tag in ['script', 'style', 'nav', 'header', 'footer',
        'aside', 'iframe', 'noscript', 'form', 'button', '.ad', '.ads',
        '.advertisement', '.social-share', '.comments', '.related']) {
      doc.querySelectorAll(tag).forEach((el) => el.remove());
    }

    // Try semantic article selectors first
    final selectors = [
      'article',
      '[role="main"]',
      '.post-content',
      '.article-body',
      '.entry-content',
      '.article-content',
      '.story-body',
      '.content-body',
      'main',
    ];

    for (final selector in selectors) {
      final el = doc.querySelector(selector);
      if (el != null) {
        final text = _cleanText(el.text);
        if (text.length > 200) return text;
      }
    }

    // Fallback: grab all paragraph text
    final paragraphs = doc.querySelectorAll('p')
        .map((p) => p.text.trim())
        .where((t) => t.length > 50)
        .join('\n\n');

    return _cleanText(paragraphs);
  }

  String _cleanText(String text) {
    return text
        .replaceAll(RegExp(r'\s+'), ' ')
        .replaceAll(RegExp(r'\n{3,}'), '\n\n')
        .trim();
  }

  String? _extractMeta(Document doc, String name) {
    return doc.querySelector('meta[name="$name"]')?.attributes['content'] ??
        doc.querySelector('meta[property="og:$name"]')?.attributes['content'];
  }

  String? _extractOgImage(Document doc) {
    return doc.querySelector('meta[property="og:image"]')?.attributes['content'];
  }
}
