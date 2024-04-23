module.exports = {
    purge: [
        './src/**/*.elm',
        './js/app.js',
        './html/index.html',
        './css/styles.css',
    ],
    darkMode: false, // or 'media' or 'class'
    theme: {
        extend: {},
    },
    variants: {
        extend: {},
    },
    plugins: [],
    safelist: [
        'bg-gray-500',
        'bg-yellow-500',
        'bg-red-500',
        'bg-green-500',
        'bg-purple-500',
        'bg-gray-100',
        'bg-yellow-100',
        'bg-red-100',
        'bg-green-100',
        'bg-purple-100',
    ]
};
