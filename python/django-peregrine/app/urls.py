from django.urls import path

from . import views

urlpatterns = [
    path("", views.index),
    path("user/<str:user_id>", views.user_info),
    path("user", views.user),
    path("serialization", views.serialization),
    path("deserialization", views.deserialization),
    path("upload", views.upload),
]
