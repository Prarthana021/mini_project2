const uploadArea = document.getElementById('uploadArea');
const fileInput = document.getElementById('fileInput');
const uploadStatus = document.getElementById('uploadStatus');
const uploadedFiles = document.getElementById('uploadedFiles');
const uploadedFilesContainer = document.getElementById('uploadedFilesContainer');
const uploadedFilesCount = document.getElementById('uploadedFilesCount');
const toggleIcon = document.getElementById('toggleIcon');
const questionInput = document.getElementById('questionInput');
const askButton = document.getElementById('askButton');
const queryStatus = document.getElementById('queryStatus');
const answerSection = document.getElementById('answerSection');
const answerContent = document.getElementById('answerContent');
const citationsSection = document.getElementById('citationsSection');

let fileCount = 0;

uploadArea.addEventListener('click', () => {
    fileInput.click();
});

uploadArea.addEventListener('dragover', (e) => {
    e.preventDefault();
    uploadArea.classList.add('dragover');
});

uploadArea.addEventListener('dragleave', () => {
    uploadArea.classList.remove('dragover');
});

uploadArea.addEventListener('drop', (e) => {
    e.preventDefault();
    uploadArea.classList.remove('dragover');
    const files = e.dataTransfer.files;
    handleFiles(files);
});

fileInput.addEventListener('change', (e) => {
    handleFiles(e.target.files);
});

function handleFiles(files) {
    Array.from(files).forEach(file => {
        uploadFile(file);
    });
}

function uploadFile(file) {
    const formData = new FormData();
    formData.append('file', file);
    formData.append('store_name', 'medical-file-search-store');
    formData.append('display_name', file.name);

    uploadStatus.className = '';
    uploadStatus.style.display = 'block';
    uploadStatus.textContent = `Uploading ${file.name}...`;

    fetch('/api/upload', {
        method: 'POST',
        body: formData
    })
    .then(response => response.json())
    .then(data => {
        if (data.success) {
            uploadStatus.className = 'success';
            uploadStatus.textContent = `Successfully uploaded: ${data.file_name}`;
            
            const fileDiv = document.createElement('div');
            fileDiv.className = 'uploaded-file';
            fileDiv.textContent = data.file_name;
            uploadedFiles.appendChild(fileDiv);
            
            fileCount++;
            updateFilesCount();
            uploadedFilesContainer.style.display = 'block';
            
            setTimeout(() => {
                uploadStatus.style.display = 'none';
            }, 3000);
        } else {
            uploadStatus.className = 'error';
            uploadStatus.textContent = `Error: ${data.error}`;
        }
    })
    .catch(error => {
        uploadStatus.className = 'error';
        uploadStatus.textContent = `Error: ${error.message}`;
    });
}

function askQuestion() {
    const question = questionInput.value.trim();
    
    if (!question) {
        alert('Please enter a question');
        return;
    }

    askButton.disabled = true;
    queryStatus.className = 'loading';
    queryStatus.style.display = 'block';
    queryStatus.textContent = 'Processing your question...';
    answerSection.style.display = 'none';

    fetch('/api/query', {
        method: 'POST',
        headers: {
            'Content-Type': 'application/json'
        },
        body: JSON.stringify({
            question: question,
            store_name: 'medical-file-search-store'
        })
    })
    .then(response => response.json())
    .then(data => {
        askButton.disabled = false;
        queryStatus.style.display = 'none';

        if (data.success) {
            answerContent.textContent = data.answer;
            answerSection.style.display = 'block';

            if (data.citations && data.citations.length > 0) {
                citationsSection.innerHTML = '<h4>Citations</h4>';
                data.citations.forEach(citation => {
                    const citationDiv = document.createElement('div');
                    citationDiv.className = 'citation';
                    citationDiv.textContent = `File: ${citation.file_name}${citation.chunk_index !== null ? ` (Chunk ${citation.chunk_index})` : ''}`;
                    citationsSection.appendChild(citationDiv);
                });
            } else {
                citationsSection.innerHTML = '';
            }
        } else {
            queryStatus.className = 'error';
            queryStatus.style.display = 'block';
            queryStatus.textContent = `Error: ${data.error}`;
        }
    })
    .catch(error => {
        askButton.disabled = false;
        queryStatus.className = 'error';
        queryStatus.style.display = 'block';
        queryStatus.textContent = `Error: ${error.message}`;
    });
}

questionInput.addEventListener('keydown', (e) => {
    if (e.key === 'Enter' && e.ctrlKey) {
        askQuestion();
    }
});

function updateFilesCount() {
    const countText = fileCount === 1 ? '1 file uploaded' : `${fileCount} files uploaded`;
    uploadedFilesCount.textContent = countText;
}

function toggleFilesList() {
    const filesList = document.getElementById('uploadedFiles');
    const isExpanded = filesList.classList.contains('expanded');
    
    if (isExpanded) {
        filesList.classList.remove('expanded');
        toggleIcon.classList.add('collapsed');
    } else {
        filesList.classList.add('expanded');
        toggleIcon.classList.remove('collapsed');
    }
}

