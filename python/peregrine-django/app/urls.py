from django.urls import path

from . import views

urlpatterns = [
    path("", views.index),
    path("user/<str:user_id>", views.get_user),
    path("user", views.create_user),
    path("serialization", views.serialization),
    path("deserialization", views.deserialization),
    path("upload", views.upload),
]
