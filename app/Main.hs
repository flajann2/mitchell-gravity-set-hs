{-# LANGUAGE OverloadedStrings #-}
module Main where

import Graphics.UI.GLFW as GLFW
import Graphics.Rendering.OpenGL as GL
import Control.Monad (unless, void)
import Data.IORef (newIORef, readIORef, modifyIORef)

-- Function to create a dodecahedron
drawDodecahedron :: IO ()
drawDodecahedron = do
    let vertices :: [(GLfloat, GLfloat, GLfloat)]
        vertices = [ (-1, -1, -1), (1, -1, -1), (1, 1, -1), (-1, 1, -1)
                   , (-1, -1, 1), (1, -1, 1), (1, 1, 1), (-1, 1, 1)
                   , (0, -1.6180339887, 1), (0, -1.6180339887, -1)
                   , (0, 1.6180339887, 1), (0, 1.6180339887, -1)
                   ]
    let faces = [ [0, 8, 4], [0, 4, 9], [0, 9, 2], [0, 2, 8]
                , [5, 11, 6], [5, 6, 10], [5, 10, 3], [5, 3, 11]
                , [7, 8, 2], [7, 2, 10], [7, 10, 6], [7, 6, 11]
                ]
    GL.renderPrimitive GL.Polygon $ mapM_ (\[a,b,c] -> do
        let (x,y,z) = vertices !! a
        GL.vertex $ GL.Vertex3 x y z) faces

main :: IO ()
main = do
    -- Initialize GLFW
    void $ GLFW.init

    -- Create a windowed mode window and its OpenGL context
    Just window <- GLFW.createWindow 640 480 "Rotating Dodecahedron" Nothing Nothing
    GLFW.makeContextCurrent (Just window)

    -- Set up rotation angle state
    angleRef <- newIORef (0.0 :: GLfloat)

    -- Set clear color and shading model
    GL.clearColor $= GL.Color4 0.2 0.2 0.2 1
    GL.shadeModel $= GL.Smooth

    -- Main loop
    let loop = do
            -- Update rotation angle
            modifyIORef angleRef (+0.30)

            -- Clear the screen and depth buffer
            GL.clear [GL.ColorBuffer]
            GL.loadIdentity
            
            -- Rotate the dodecahedron around the Y axis
            angle <- readIORef angleRef
            GL.rotate angle (GL.Vector3 (0 :: GLfloat) (1 :: GLfloat) (0 :: GLfloat))

            -- Draw the dodecahedron
            drawDodecahedron

            -- Swap front and back buffers
            GLFW.swapBuffers window
            
            -- Poll for and process events
            GLFW.pollEvents

            -- Continue the loop until the window is closed
            shouldClose <- GLFW.windowShouldClose window
            unless shouldClose loop

    loop

    -- Cleanup and exit
--     GLFW.destroyWindow window
--     GLFW.terminateimport Graphics.UI.GLFW as GLFW
