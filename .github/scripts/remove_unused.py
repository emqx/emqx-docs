import os
import sys
import json

directory_file = sys.argv[1]
docs_path = sys.argv[2]
scan_subdir = sys.argv[3] if len(sys.argv) > 3 else None

# Keep legacy entry points reachable without adding duplicate sidebar entries.
LEGACY_ENTRY_POINTS = (
    'en_US/develop/data-integration/introduction.md',
    'en_US/guides/access-control/overview.md',
    'en_US/get-started/getting-started.md',
    'zh_CN/develop/data-integration/introduction.md',
    'zh_CN/guides/access-control/overview.md',
    'zh_CN/get-started/getting-started.md',
)


def get_markdown_file(dir_config, base_path):
    current_files = []
    for row in dir_config:
        if row.get('path'):
            current_files.append(
                f'{base_path}/index.md' if row['path'] == './'
                else f'{base_path}/{row["path"]}.md'
            )
        if row.get('children'):
            current_files += get_markdown_file(row['children'], base_path)
    return current_files


def flatten_config(config):
    if isinstance(config, dict):
        return [item for sublist in config.values() for item in sublist]
    return config


if __name__ == '__main__':
    r = open(f'{docs_path}/{directory_file}', 'r')
    directory_config = json.load(r)
    markdown_files = get_markdown_file(flatten_config(directory_config['cn']), f'{docs_path}/zh_CN')
    markdown_files += get_markdown_file(flatten_config(directory_config['en']), f'{docs_path}/en_US')
    markdown_files += get_markdown_file(flatten_config(directory_config['ja']), f'{docs_path}/ja_JP')
    markdown_files.extend(os.path.join(docs_path, path) for path in LEGACY_ENTRY_POINTS)

    walk_root = f'{docs_path}/{scan_subdir}' if scan_subdir else docs_path

    for file_path, dir_list, file_list in os.walk(walk_root):
        for file_name in file_list:
            if not file_name.endswith('.md'):
                continue
            with open(os.path.join(file_path, file_name), 'r', encoding='utf-8') as f:
                lines = f.readlines()
                for line in lines:
                    if line.strip().startswith('<!--@include:'):
                        include_file = line.split('<!--@include: ')[1].split('-->')[0]
                        include_file_path = os.path.join(file_path, include_file)
                        include_file_path = os.path.normpath(include_file_path)
                        markdown_files.append(include_file_path)

    for file_path, dir_list, file_list in os.walk(walk_root):
        for file_name in file_list:
            if not file_name.endswith('.md'):
                continue
            if os.path.join(file_path, file_name) not in markdown_files:
                print(f'Remove {os.path.join(file_path, file_name)}')
                os.remove(os.path.join(file_path, file_name))
