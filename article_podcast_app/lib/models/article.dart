class Article {
  final String id;
  final String title;
  final String url;
  final String content;
  final String? description;
  final String? imageUrl;
  final String? source;
  final DateTime? publishedAt;
  bool isSelected;

  Article({
    required this.id,
    required this.title,
    required this.url,
    required this.content,
    this.description,
    this.imageUrl,
    this.source,
    this.publishedAt,
    this.isSelected = false,
  });

  Article copyWith({bool? isSelected}) => Article(
        id: id,
        title: title,
        url: url,
        content: content,
        description: description,
        imageUrl: imageUrl,
        source: source,
        publishedAt: publishedAt,
        isSelected: isSelected ?? this.isSelected,
      );

  Map<String, dynamic> toJson() => {
        'id': id,
        'title': title,
        'url': url,
        'content': content,
        'description': description,
        'imageUrl': imageUrl,
        'source': source,
        'publishedAt': publishedAt?.toIso8601String(),
        'isSelected': isSelected,
      };

  factory Article.fromJson(Map<String, dynamic> json) => Article(
        id: json['id'] as String,
        title: json['title'] as String,
        url: json['url'] as String,
        content: json['content'] as String,
        description: json['description'] as String?,
        imageUrl: json['imageUrl'] as String?,
        source: json['source'] as String?,
        publishedAt: json['publishedAt'] != null
            ? DateTime.parse(json['publishedAt'] as String)
            : null,
        isSelected: json['isSelected'] as bool? ?? false,
      );
}
